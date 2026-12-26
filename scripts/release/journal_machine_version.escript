#!/usr/bin/env escript
%% -*- coding: utf-8 -*-
%% journal_machine_version.escript — B-31「Journal 机器版本只升不降」只读探针。
%%
%% 与 scripts/release/validate_boot_config.escript 同层；启动守卫（--node-name
%% 判定 journal_machine_version_ahead_of_release 等）覆盖发布链的启动前窗口，本工具
%% 服务于两个身份无关的场景：
%%   ① 离线升级一致性备份的清单（旧节点已停、候选未启动，落盘机器版本入档）；
%%   ② rollback/恢复点的降版判定（目标 release 机器版本 vs 当前落盘有效版本）——
%%      此时落盘身份可能已重签为候选名，按身份走的启动守卫会把节点差异先报出来，
%%      机器版本判定必须独立于身份。
%%
%% 用法:
%%   journal_machine_version.escript release <release_root>
%%       打印 RELEASE_MACHINE_VERSION=<n|unknown>（候选 release 自带
%%       imboy_journal_wal_machine beam 的 version()；beam 缺失/加载失败/版本非整数
%%       均按 unknown）。
%%   journal_machine_version.escript store <data_dir>
%%       打印 JOURNAL_ON_DISK_VERSION=<n|none|unknown>（ra/*/<成员> 下 RASN meta
%%       的 machine_version 与 ra/wal/*.wal、成员目录 .segment 里升级条目的最大值；
%%       无任何信号 = none；目录/文件读不出或 RASN/WAL 损坏 = unknown）。
%%   journal_machine_version.escript --self-test
%%       夹具自测（快照 meta / 升级条目 / 全新目录 / 损坏文件）。
%%
%% 只读：不写任何文件、不开 DETS、不加载业务库代码（release 侧仅加载一个纯模块
%% 读常量）。判定口径与 validate_boot_config.escript 的落盘扫描一致（RASN 头
%% meta machine_version + wal ETF 升级条目字节特征；读取失败 fail-closed 返回
%% unknown），实现为独立副本——escript 之间无法共享代码；两侧都以 --self-test
%% 与沙箱实测覆盖。

-mode(compile).
-export([main/1]).
-include_lib("kernel/include/file.hrl").

main(["--self-test"]) ->
    Failed = self_test(),
    case Failed of
        [] -> io:format("MACHINE_VERSION_SELF_TEST=PASS~n"), halt(0);
        _ ->
            [io:format("MACHINE_VERSION_SELF_TEST=FAIL ~p got=~p~n", [N, Got]) ||
                {N, Got, _Expect} <- Failed],
            halt(1)
    end;
main(["release", ReleaseRoot]) ->
    case release_machine_version(ReleaseRoot) of
        {ok, N} -> io:format("RELEASE_MACHINE_VERSION=~p~n", [N]), halt(0);
        unknown -> io:format("RELEASE_MACHINE_VERSION=unknown~n"), halt(0)
    end;
main(["store", DataDir]) ->
    case on_disk_machine_version(DataDir) of
        {ok, N} -> io:format("JOURNAL_ON_DISK_VERSION=~p~n", [N]), halt(0);
        none -> io:format("JOURNAL_ON_DISK_VERSION=none~n"), halt(0);
        unknown -> io:format("JOURNAL_ON_DISK_VERSION=unknown~n"), halt(0)
    end;
main(_) ->
    io:format(standard_error,
        "usage: journal_machine_version.escript release <release_root> | store <data_dir> | --self-test~n", []),
    halt(64).

%% ---------------------------------------------------------------------------
%% release 侧：候选 release 自带 beam 里的版本常量（整数常量才有效）。
%% ---------------------------------------------------------------------------
release_machine_version(ReleaseRoot) ->
    try
        EbinDirs = lists:sort(
            filelib:wildcard(filename:join([ReleaseRoot, "lib", "imboy_journal-*/ebin"]))
        ),
        case EbinDirs of
            [] ->
                unknown;
            _ ->
                EbinDir = lists:last(EbinDirs),
                Beam = filename:join(EbinDir, "imboy_journal_wal_machine.beam"),
                case filelib:is_file(Beam) of
                    true ->
                        unload_release_machine(),
                        _ = code:del_path(EbinDir),
                        _ = code:add_patha(EbinDir),
                        Res =
                            try {ok, imboy_journal_wal_machine:version()}
                            catch _:_ -> unknown
                            after
                                _ = code:del_path(EbinDir),
                                unload_release_machine()
                            end,
                        case Res of
                            {ok, N} when is_integer(N), N >= 0 -> {ok, N};
                            _ -> unknown
                        end;
                    false ->
                        unknown
                end
        end
    catch
        _:_ -> unknown
    end.

unload_release_machine() ->
    _ = code:purge(imboy_journal_wal_machine),
    _ = code:delete(imboy_journal_wal_machine),
    _ = code:purge(imboy_journal_wal_machine),
    ok.

%% ---------------------------------------------------------------------------
%% 落盘侧：全部成员目录（ra/ 下除 wal 外的目录）+ ra/wal/*.wal 的最大有效版本。
%% 读不出/损坏 ⇒ unknown（fail-closed）；无成员目录且无升级条目 ⇒ none。
%% ---------------------------------------------------------------------------
on_disk_machine_version(DataDir) ->
    RaDir = filename:join(DataDir, "ra"),
    case file:list_dir(RaDir) of
        {error, enoent} ->
            none;
        {error, _} ->
            unknown;
        {ok, Entries} ->
            Members = [
                filename:join(RaDir, E)
             || E <- Entries, E =/= "wal", filelib:is_dir(filename:join(RaDir, E))
            ],
            MemberResults = lists:append([scan_member_dir(M) || M <- Members]),
            WalResults =
                case file:list_dir(filename:join(RaDir, "wal")) of
                    {error, enoent} ->
                        [];
                    {error, _} ->
                        [unknown];
                    {ok, WalEntries} ->
                        WalFiles = [
                            filename:join([RaDir, "wal", W])
                         || W <- WalEntries, filename:extension(W) =:= ".wal"
                        ],
                        [wal_scan_machine_versions(F) || F <- WalFiles]
                end,
            combine_results(MemberResults ++ WalResults)
    end.

scan_member_dir(MemberDir) ->
    case list_all_files(MemberDir) of
        {error, _} ->
            [unknown];
        {ok, Files} ->
            Rasn = [rasn_meta_machine_version(F) || F <- Files],
            Segments = [
                wal_scan_machine_versions(F)
             || F <- Files, filename:extension(F) =:= ".segment"
            ],
            Rasn ++ Segments
    end.

combine_results(Results) ->
    case lists:member(unknown, Results) of
        true ->
            unknown;
        false ->
            case fold_max([{ok, N} || {ok, N} <- Results]) of
                {ok, N} -> {ok, N};
                none -> none
            end
    end.

fold_max(List) ->
    fold_max(List, none).
fold_max([], Acc) ->
    Acc;
fold_max([{ok, N} | Rest], none) ->
    fold_max(Rest, {ok, N});
fold_max([{ok, N} | Rest], {ok, Acc}) when N > Acc ->
    fold_max(Rest, {ok, N});
fold_max([_ | Rest], Acc) ->
    fold_max(Rest, Acc).

list_all_files(Root) ->
    case file:list_dir(Root) of
        {error, Reason} -> {error, Reason};
        {ok, Entries} -> list_all_files(Root, Entries, [])
    end.
list_all_files(_Root, [], Acc) ->
    {ok, Acc};
list_all_files(Root, [E | Rest], Acc0) ->
    Path = filename:join(Root, E),
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} ->
            case list_all_files(Path) of
                {ok, Sub} -> list_all_files(Root, Rest, Acc0 ++ Sub);
                {error, Reason} -> {error, {subdir_unreadable, Reason}}
            end;
        {ok, #file_info{type = regular}} ->
            list_all_files(Root, Rest, [Path | Acc0]);
        {ok, _} ->
            {error, unsupported_file_type};
        {error, Reason} ->
            {error, {entry_unreadable, Reason}}
    end.

%% RASN 头：magic(4) + version(1) + crc(4) + metaLen(4)，meta 为 term_to_binary 的
%% map，含 machine_version（与 journal_node_rekey.escript dat_meta 同口径；
%% 不带 [safe]——escript VM 未加载 ra 的 atom 表，[safe] 会把合法 meta 误判为坏）。
%% 非 RASN 文件返回 none；RASN 头/meta 异常返回 unknown。
rasn_meta_machine_version(Path) ->
    case file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try
                case file:pread(Fd, 0, 13) of
                    eof ->
                        none;
                    {ok, <<"RASN", _V:8, _Crc:32, MetaSize:32/unsigned>>}
                        when MetaSize > 0, MetaSize =< 1048576 ->
                        case file:pread(Fd, 13, MetaSize) of
                            {ok, MetaBin} when byte_size(MetaBin) =:= MetaSize ->
                                case try binary_to_term(MetaBin) catch _:_ -> corrupt end of
                                    #{machine_version := MV} when is_integer(MV), MV >= 0 ->
                                        {ok, MV};
                                    #{machine_version := _} ->
                                        unknown;
                                    Map when is_map(Map) ->
                                        none;
                                    _ ->
                                        unknown
                                end;
                            {ok, _} ->
                                unknown;
                            eof ->
                                unknown;
                            {error, _} ->
                                unknown
                        end;
                    {ok, <<"RASN", _/binary>>} ->
                        unknown;
                    {ok, _} ->
                        none;
                    {error, _} ->
                        unknown
                end
            after
                ok = file:close(Fd)
            end;
        {error, _} ->
            unknown
    end.

%% ra/wal/*.wal：条目体是 term_to_binary。机器版本升级在 ra 3.3 里是
%% {noop, #{ts => T}, MacVer}（当选 leader 追加，MacVer = 代码版本；本仓 vendored
%% ra c5a8934 v3.3.0 实证，imboy-journal 运维手册第 6 节的 {machine_version,Old,New}
%% 是旧版形态，一并扫描兼容）。读错误返回 unknown；读得到但没有匹配特征按 none。
wal_scan_machine_versions(Path) ->
    %% 分块读（4MB 块 + 128B 重叠）避免大日志/大段文件整读内存；条目跨越块边界
    %% 由重叠兜住（升级条目字节长度 < 128）。
    case file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try
                scan_chunks(Fd, <<>>, none)
            after
                ok = file:close(Fd)
            end;
        {error, _} ->
            unknown
    end.

scan_chunks(Fd, Carry, Acc) ->
    case file:read(Fd, 4194304) of
        {ok, Chunk} ->
            Bin = <<Carry/binary, Chunk/binary>>,
            NextAcc = fold_bin_mvs(Bin, Acc),
            KeepLen = min(byte_size(Bin), 128),
            NextCarry = binary:part(Bin, byte_size(Bin) - KeepLen, KeepLen),
            scan_chunks(Fd, NextCarry, NextAcc);
        eof ->
            Acc;
        {error, _} ->
            unknown
    end.

fold_bin_mvs(Bin, Acc) ->
    MvPats = [<<119, 15, "machine_version">>, <<118, 0, 15, "machine_version">>],
    MvNew =
        [decode_upgrade_new(Bin, P + Len)
         || Pat <- MvPats, {P, Len} <- binary:matches(Bin, Pat)],
    NoopNew =
        [decode_noop_version(Bin, P + Len)
         || Pat <- noop_patterns(),
            {P, Len} <- binary:matches(Bin, Pat)],
    fold_max(MvNew ++ NoopNew ++ [Acc]).

noop_patterns() ->
    [<<119, 4, "noop">>, <<118, 0, 4, "noop">>].

%% {noop, #{ts => T}, MacVer} 的 ETF 形态：noop atom 之后紧跟单键小 map
%%（SMALL_MAP_EXT 116 + 1 个键 + atom ts + 整数），map 之后是版本整数。
decode_noop_version(Bin, P) ->
    case Bin of
        <<_:P/binary, 116, 0, 0, 0, 1, 119, 2, $t, $s, Rest/binary>> ->
            case decode_etf_int(Rest, 0) of
                {ok, _Ts, Off} ->
                    case decode_etf_int(Rest, Off) of
                        {ok, New, _} -> {ok, New};
                        _ -> none
                    end;
                _ ->
                    none
            end;
        _ ->
            none
    end.

decode_upgrade_new(Bin, P) ->
    case decode_etf_int(Bin, P) of
        {ok, _Old, P1} ->
            case decode_etf_int(Bin, P1) of
                {ok, New, _} when is_integer(New), New >= 0 -> {ok, New};
                _ -> none
            end;
        _ ->
            none
    end.

decode_etf_int(Bin, P) when P < byte_size(Bin) ->
    case Bin of
        <<_:P/binary, 97, I, _/binary>> ->
            {ok, I, P + 2};
        <<_:P/binary, 98, I:32/unsigned-integer, _/binary>> ->
            {ok, I, P + 5};
        <<_:P/binary, 110, N, 0, V:(N*8)/unsigned-little-integer, _/binary>> when N =< 8 ->
            {ok, V, P + 3 + N};
        _ ->
            none
    end;
decode_etf_int(_Bin, _P) ->
    none.

%% ---------------------------------------------------------------------------
%% --self-test：夹具与 validate_boot_config.escript 的机器版本用例同一套字节形态。
%% ---------------------------------------------------------------------------
self_test() ->
    Root = filename:join([os:getenv("TMPDIR", "/tmp"), "imboy-mv-probe-" ++ os:getpid()]),
    ok = filelib:ensure_dir(filename:join([Root, "x"])),
    %% 快照 meta 记 60 的成员目录 + 一份带 {machine_version, 58, 60} 升级条目的 wal。
    SnapDir = filename:join([Root, "snap-store", "ra", "IMBOY_1", "snapshots"]),
    ok = filelib:ensure_dir(filename:join(SnapDir, "x")),
    Meta = term_to_binary(#{index => 1, term => 1, cluster => #{}, machine_version => 60}),
    ok = file:write_file(filename:join(SnapDir, "1.rasn"),
        [<<"RASN", 1:8, 0:32, (byte_size(Meta)):32/integer>>, Meta]),
    WalDir = filename:join([Root, "snap-store", "ra", "wal"]),
    ok = filelib:ensure_dir(filename:join(WalDir, "x")),
    Term = term_to_binary({batch_write, {machine_version, 58, 60}}),
    ok = file:write_file(filename:join(WalDir, "0000000000000001.wal"),
        [<<"RAWA", 1:8, 0:32/integer>>, Term]),
    %% ra 3.3 真实升级条目形态：{noop, #{ts => T}, MacVer}（单独目录验证该分支）。
    NoopDir = filename:join([Root, "noop-store", "ra", "wal"]),
    ok = filelib:ensure_dir(filename:join(NoopDir, "x")),
    NoopTerm = term_to_binary({noop, #{ts => 1797426192000}, 60}),
    ok = file:write_file(filename:join(NoopDir, "0000000000000001.wal"),
        [<<"RAWA", 1:8, 0:32/integer>>, NoopTerm]),
    %% 全新目录：只有 wal 脚手架，无任何版本信号。
    FreshDir = filename:join([Root, "fresh-store", "ra", "wal"]),
    ok = filelib:ensure_dir(filename:join(FreshDir, "x")),
    ok = file:write_file(filename:join(FreshDir, "0000000000000001.wal"),
        [<<"RAWA", 1:8, 0:32/integer>>, term_to_binary({other, cmd})]),
    %% 段文件里的升级条目（ra 截断后 noop 升级条目在 .segment 内，实测形态）。
    SegDir = filename:join([Root, "seg-store", "ra", "IMBOY_1"]),
    ok = filelib:ensure_dir(filename:join(SegDir, "x")),
    SegTerm = term_to_binary({noop, #{ts => 1797426192000}, 60}),
    ok = file:write_file(filename:join(SegDir, "0000000000000001.segment"),
        [<<"RASG", 0:16>>, SegTerm]),
    %% 损坏 RASN（头/meta 截断）→ unknown（fail-closed）。
    BadDir = filename:join([Root, "bad-store", "ra", "IMBOY_1"]),
    ok = filelib:ensure_dir(filename:join(BadDir, "x")),
    ok = file:write_file(filename:join(BadDir, "broken.rasn"), <<"RASN", 1:8, 0:32, 999999:32>>),
    %% RASN 头合法但 meta 不是合法 ETF → unknown。
    CorruptDir = filename:join([Root, "corrupt-store", "ra", "IMBOY_1"]),
    ok = filelib:ensure_dir(filename:join(CorruptDir, "x")),
    ok = file:write_file(filename:join(CorruptDir, "broken.rasn"),
        [<<"RASN", 1:8, 0:32, 8:32/integer>>, binary:copy(<<255>>, 8)]),
    Cases =
        [
            {"store_snap60_wal60", on_disk_machine_version(filename:join(Root, "snap-store")), {ok, 60}},
            {"store_fresh_none", on_disk_machine_version(filename:join(Root, "fresh-store")), none},
            {"store_noop_wal60", on_disk_machine_version(filename:join(Root, "noop-store")), {ok, 60}},
            {"store_segment_noop60", on_disk_machine_version(filename:join(Root, "seg-store")), {ok, 60}},
            {"store_bad_rasn_unknown", on_disk_machine_version(filename:join(Root, "bad-store")), unknown},
            {"store_corrupt_rasn_unknown", on_disk_machine_version(filename:join(Root, "corrupt-store")), unknown},
            {"store_absent_none", on_disk_machine_version(filename:join(Root, "missing")), none},
            {"release_unknown", release_machine_version(filename:join(Root, "no-such-release")), unknown}
        ],
    Failed =
        [{N, Got, Expect} || {N, Got, Expect} <- Cases, Got =/= Expect],
    rm_rf(Root),
    Failed.

rm_rf(Root) ->
    case file:list_dir(Root) of
        {ok, Entries} ->
            lists:foreach(
                fun(E) ->
                    P = filename:join(Root, E),
                    case filelib:is_dir(P) of
                        true -> rm_rf(P);
                        false -> ok = file:delete(P)
                    end
                end,
                Entries),
            ok = file:del_dir(Root);
        {error, _} ->
            ok
    end.
