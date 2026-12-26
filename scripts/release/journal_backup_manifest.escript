#!/usr/bin/env escript
%% -*- erlang -*-
%% journal_backup_manifest.escript — B-31 升级前 Journal 备份清单生成与恢复前校验。
%%
%% 背景：旧版离线升级备份用 BusyBox/GNU 混合工具拼 manifest，`find -printf` 在
%% BusyBox find 上不可用且错误被管道吞掉，导致顶层 total_bytes 恒 0（B-36/P1-01）。
%% 本工具用 Erlang 复现同一清单语义，并提供恢复前的 fail-closed 校验：
%%
%% 用法:
%%   journal_backup_manifest.escript write <backup_tmp_dir> <source_dir> <candidate_release>
%%       <created_at_utc> <machine_version_on_disk> <candidate_machine_version> <expected_file_count>
%%       枚举 <backup_tmp_dir> 下全部常规文件（排除 preupgrade-manifest.json），
%%       逐文件 size/sha256（流式）累加 file_count/total_bytes（Erlang 任意精度整数，
%%       >4GiB 不溢出），写 preupgrade-manifest.json（含 manifest_version/status/
%%       completed），输出 BACKUP_MANIFEST_WRITE=ok file_count=<n> total_bytes=<m>。
%%   journal_backup_manifest.escript verify <backup_dir> [<expected_source_dir>]
%%       恢复前校验：目录可读、manifest 可解析且字段齐全、file_count/total_bytes
%%       与 entries 一致、entries 与备份目录实际文件集合逐项一致（缺失/多余均拒）、
%%       逐文件 size/sha256 与备份目录实际内容一致。任何异常 exit 1 并输出
%%       BACKUP_MANIFEST=FAIL reason=<reason>（fail-closed）。
%%       历史 manifest 兼容规则（显式、且仍做逐文件全量 sha256 校验）：
%%         * manifest 无 manifest_version/status/completed 三字段 = 旧版 schema；
%%         * 旧版 total_bytes 缺失或为 0 而 entries 之和 > 0 ⇒ 允许，
%%           compat=legacy_total_bytes_missing | legacy_total_bytes_zero；
%%         * 旧版 total_bytes 非零但与 entries 之和不等 ⇒ 拒绝（篡改/损坏）；
%%         * 新版（带上述字段）任何 total_bytes 缺失/不一致 ⇒ 拒绝；
%%         * 另：旧版 schema 且 total_bytes 正确 ⇒ compat=legacy_schema。
%%   journal_backup_manifest.escript sum <dir>
%%       只 stat 不 hash 地统计目录下常规文件数与字节数（用于 >4GiB 口径测试），
%%       输出 BACKUP_MANIFEST_SUM=ok file_count=<n> total_bytes=<m>。
%%   journal_backup_manifest.escript --self-test
%%
%% 只读（write 只写目标目录内的 preupgrade-manifest.json）：不开 DETS、不加载业务库。

-mode(compile).
-export([main/1]).
-include_lib("kernel/include/file.hrl").

-define(MANIFEST_NAME, "preupgrade-manifest.json").
-define(MANIFEST_VERSION, 1).
-define(CHUNK, 1048576).

main(["--self-test"]) ->
    Failed = self_test(),
    case Failed of
        [] -> io:format("BACKUP_MANIFEST_SELF_TEST=PASS~n"), halt(0);
        _ ->
            [io:format("BACKUP_MANIFEST_SELF_TEST=FAIL ~p got=~p expected=~p~n", [N, Got, Expect]) ||
                {N, Got, Expect} <- Failed],
            halt(1)
    end;
main(["write", TmpDir, SourceDir, CandidateRelease, Stamp, MvStore, MvRelease, ExpectedCount]) ->
    case run_write(TmpDir, SourceDir, CandidateRelease, Stamp, MvStore, MvRelease, ExpectedCount) of
        {ok, Line} ->
            io:format("~s~n", [Line]),
            halt(0);
        {fail, Line} ->
            io:format("~s~n", [Line]),
            halt(1)
    end;
main(["verify", Dir]) ->
    emit_verify(run_verify(Dir, undefined));
main(["verify", Dir, ExpectedSource]) ->
    emit_verify(run_verify(Dir, ExpectedSource));
main(["fingerprint", DataDir, BaselinePath, UpgradeBackup, Stamp, RaEbin]) ->
    emit_verify(run_fingerprint(DataDir, BaselinePath, UpgradeBackup, Stamp, RaEbin));
main(["verify-baseline", DataDir, BaselinePath, RaEbin]) ->
    emit_verify(run_verify_baseline(DataDir, BaselinePath, RaEbin));
main(["sum", Dir]) ->
    case run_sum(Dir) of
        {ok, Line} ->
            io:format("~s~n", [Line]),
            halt(0);
        {fail, Line} ->
            io:format("~s~n", [Line]),
            halt(1)
    end;
main(_) ->
    io:format(standard_error,
        "usage: journal_backup_manifest.escript write <tmp_dir> <source_dir> <candidate_release> "
        "<stamp> <mv_store> <mv_release> <expected_count> | verify <backup_dir> [source_dir] | "
        "fingerprint <data_dir> <baseline_json> <upgrade_backup> <stamp> <ra_ebin> | "
        "verify-baseline <data_dir> <baseline_json> <ra_ebin> | sum <dir> | --self-test~n",
        []),
    halt(64).

emit_verify({ok, Line}) ->
    io:format("~s~n", [Line]),
    halt(0);
emit_verify({fail, Line}) ->
    io:format("~s~n", [Line]),
    halt(1).

%% ---------------------------------------------------------------------------
%% write
%% ---------------------------------------------------------------------------
run_write(TmpDir, SourceDir, CandidateRelease, Stamp, MvStoreRaw, MvReleaseRaw, ExpectedRaw) ->
    try
        ok = ensure_dir_readable(TmpDir),
        {ok, MvStore} = parse_version(MvStoreRaw, machine_version_on_disk),
        {ok, MvRelease} = parse_version(MvReleaseRaw, candidate_machine_version),
        {ok, ExpectedCount} = parse_nonneg_int(ExpectedRaw, expected_file_count),
        {ok, Files} = scan_files(TmpDir),
        Count = length(Files),
        case Count =:= ExpectedCount of
            true -> ok;
            false -> fail(write_fail, ["count_mismatch expected=", integer_to_list(ExpectedCount),
                " actual=", integer_to_list(Count)])
        end,
        {Entries, TotalBytes, _} =
            lists:foldl(
                fun({Rel, Abs, Size}, {EntAcc, SumAcc, First}) ->
                    {ok, Sha} = sha256_file(Abs),
                    Entry = #{
                        <<"path">> => Rel,
                        <<"size">> => Size,
                        <<"sha256">> => Sha
                    },
                    {EntAcc ++ [Entry], SumAcc + Size, First andalso false}
                end,
                {[], 0, true},
                Files
            ),
        case Count =:= 0 of
            true -> fail(write_fail, ["empty_payload"]);
            false -> ok
        end,
        Manifest = #{
            <<"manifest_version">> => ?MANIFEST_VERSION,
            <<"status">> => <<"complete">>,
            <<"completed">> => true,
            <<"created_at_utc">> => unicode:characters_to_binary(Stamp),
            <<"source_dir">> => unicode:characters_to_binary(SourceDir),
            <<"candidate_release">> => unicode:characters_to_binary(CandidateRelease),
            <<"machine_version_on_disk">> => MvStore,
            <<"candidate_machine_version">> => MvRelease,
            <<"file_count">> => Count,
            <<"total_bytes">> => TotalBytes,
            <<"files">> => Entries
        },
        Json = render_manifest(Manifest),
        ManifestPath = filename:join(TmpDir, ?MANIFEST_NAME),
        TmpPath = ManifestPath ++ ".tmp",
        ok = file:write_file(TmpPath, Json),
        ok = file:rename(TmpPath, ManifestPath),
        {ok, io_lib:format("BACKUP_MANIFEST_WRITE=ok file_count=~p total_bytes=~p",
            [Count, TotalBytes])}
    catch
        throw:{write_fail, Reason} ->
            {fail, ["BACKUP_MANIFEST_WRITE=FAIL reason=", flat_reason(Reason)]};
        throw:{verify_fail, Reason} ->
            {fail, ["BACKUP_MANIFEST_WRITE=FAIL reason=", flat_reason(Reason)]};
        Class:Reason ->
            {fail, ["BACKUP_MANIFEST_WRITE=FAIL reason=", flat_reason({Class, Reason})]}
    end.

render_manifest(M) ->
    Files = maps:get(<<"files">>, M),
    FileLines = [
        [
            "    {\"path\":", json_string(P), ",\"size\":", integer_to_list(S),
            ",\"sha256\":\"", Sha, "\"}"
        ]
     || #{<<"path">> := P, <<"size">> := S, <<"sha256">> := Sha} <- Files
    ],
    Joined = join_with(<<",\n">>, FileLines),
    iolist_to_binary([
        "{\n",
        "  \"manifest_version\": ", integer_to_list(maps:get(<<"manifest_version">>, M)), ",\n",
        "  \"status\": \"", maps:get(<<"status">>, M), "\",\n",
        "  \"completed\": true,\n",
        "  \"created_at_utc\": ", json_string(maps:get(<<"created_at_utc">>, M)), ",\n",
        "  \"source_dir\": ", json_string(maps:get(<<"source_dir">>, M)), ",\n",
        "  \"candidate_release\": ", json_string(maps:get(<<"candidate_release">>, M)), ",\n",
        "  \"machine_version_on_disk\": ", integer_to_list(maps:get(<<"machine_version_on_disk">>, M)), ",\n",
        "  \"candidate_machine_version\": ", integer_to_list(maps:get(<<"candidate_machine_version">>, M)), ",\n",
        "  \"file_count\": ", integer_to_list(maps:get(<<"file_count">>, M)), ",\n",
        "  \"total_bytes\": ", integer_to_list(maps:get(<<"total_bytes">>, M)), ",\n",
        "  \"files\": [\n",
        Joined,
        "\n  ]\n}\n"
    ]).

join_with(_Sep, []) -> [];
join_with(_Sep, [One]) -> One;
join_with(Sep, [H | T]) -> [H, Sep | join_with(Sep, T)].

json_string(Bin) when is_binary(Bin) ->
    [$", json_escape(Bin), $"].

json_escape(<<>>) -> [];
json_escape(<<C, Rest/binary>>) ->
    Esc =
        case C of
            $" -> <<"\\\"">>;
            $\\ -> <<"\\\\">>;
            $\n -> <<"\\n">>;
            $\r -> <<"\\r">>;
            $\t -> <<"\\t">>;
            _ when C < 16#20 ->
                HI = hex_digit(C bsr 4),
                LO = hex_digit(C band 15),
                <<"\\u00", HI, LO>>;
            _ ->
                <<C>>
        end,
    [Esc | json_escape(Rest)].

hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $a + (N - 10).

%% ---------------------------------------------------------------------------
%% verify
%% ---------------------------------------------------------------------------
run_verify(Dir, ExpectedSource) ->
    try
        ok = ensure_dir_readable(Dir),
        ManifestPath = filename:join(Dir, ?MANIFEST_NAME),
        Bin =
            case file:read_file(ManifestPath) of
                {ok, B} -> B;
                {error, enoent} -> fail(verify_fail, <<"manifest_missing">>);
                {error, R} -> fail(verify_fail, ["manifest_unreadable:", atom_to_list(R)])
            end,
        M =
            try json:decode(Bin) of
                Map when is_map(Map) -> Map;
                _ -> fail(verify_fail, <<"manifest_not_a_map">>)
            catch
                _:_ -> fail(verify_fail, <<"manifest_unparsable">>)
            end,
        CreatedAt = require_string(M, <<"created_at_utc">>),
        SourceDir = require_string(M, <<"source_dir">>),
        CandidateRelease = require_string(M, <<"candidate_release">>),
        _ = CandidateRelease,
        _ = CreatedAt,
        case ExpectedSource of
            undefined -> ok;
            Expected ->
                case SourceDir =:= unicode:characters_to_binary(Expected) of
                    true -> ok;
                    false -> fail(verify_fail, <<"manifest_source_dir_mismatch">>)
                end
        end,
        MvStore = require_version(M, <<"machine_version_on_disk">>),
        MvRelease = require_version(M, <<"candidate_machine_version">>),
        _ = {MvStore, MvRelease},
        {IsLegacy, StatusCompat} = check_completion_fields(M),
        IsLegacy andalso StatusCompat =:= none orelse ok,
        FileCount = require_int(M, <<"file_count">>),
        FilesRaw =
            case maps:get(<<"files">>, M, undefined) of
                L when is_list(L) -> L;
                _ -> fail(verify_fail, <<"manifest_files_invalid">>)
            end,
        case length(FilesRaw) =:= FileCount andalso FileCount > 0 of
            true -> ok;
            false -> fail(verify_fail, <<"manifest_file_count_mismatch">>)
        end,
        Entries = [validate_entry(E) || E <- FilesRaw],
        EntryMap = maps:from_list([{Path, {Size, Sha}} || {Path, Size, Sha} <- Entries]),
        case maps:size(EntryMap) =:= length(Entries) of
            true -> ok;
            false -> fail(verify_fail, <<"manifest_duplicate_path">>)
        end,
        {ok, ActualFiles} = scan_files(Dir),
        ActualMap = maps:from_list([{Rel, {Abs, Size}} || {Rel, Abs, Size} <- ActualFiles]),
        EntryPaths = lists:sort(maps:keys(EntryMap)),
        ActualPaths = lists:sort(maps:keys(ActualMap)),
        case [P || P <- EntryPaths, not maps:is_key(P, ActualMap)] of
            [] -> ok;
            [Missing | _] ->
                fail(verify_fail, ["backup_file_missing:", printable_path(Missing)])
        end,
        case [P || P <- ActualPaths, not maps:is_key(P, EntryMap)] of
            [] -> ok;
            [Extra | _] ->
                fail(verify_fail, ["backup_file_extra:", printable_path(Extra)])
        end,
        Sum =
            lists:foldl(
                fun(Path, Acc) ->
                    {ExpSize, ExpSha} = maps:get(Path, EntryMap),
                    {Abs, ActualSize} = maps:get(Path, ActualMap),
                    case ActualSize =:= ExpSize of
                        true -> ok;
                        false -> fail(verify_fail, ["backup_file_size_mismatch:", printable_path(Path)])
                    end,
                    {ok, ActualSha} = sha256_file(Abs),
                    case ActualSha =:= ExpSha of
                        true -> ok;
                        false -> fail(verify_fail, ["backup_file_sha256_mismatch:", printable_path(Path)])
                    end,
                    Acc + ActualSize
                end,
                0,
                EntryPaths
            ),
        TotalField =
            case maps:find(<<"total_bytes">>, M) of
                {ok, TV} when is_integer(TV), TV >= 0 -> TV;
                {ok, _} -> fail(verify_fail, <<"manifest_total_bytes_invalid">>);
                error when IsLegacy -> undefined;
                error -> fail(verify_fail, <<"manifest_total_bytes_missing">>)
            end,
        Compat =
            case TotalField of
                undefined ->
                    <<"legacy_total_bytes_missing">>;
                TotalVal when TotalVal =:= Sum ->
                    case {IsLegacy, StatusCompat} of
                        {true, _} ->
                            case TotalVal of
                                0 -> <<"legacy_total_bytes_zero">>;
                                _ -> <<"legacy_schema">>
                            end;
                        {false, _} ->
                            <<"none">>
                    end;
                TotalVal when TotalVal =:= 0, IsLegacy, Sum > 0 ->
                    <<"legacy_total_bytes_zero">>;
                _ ->
                    fail(verify_fail, <<"manifest_total_bytes_mismatch">>)
            end,
        {ok, io_lib:format("BACKUP_MANIFEST=OK file_count=~p total_bytes=~p compat=~s",
            [FileCount, Sum, Compat])}
    catch
        throw:{verify_fail, Reason} ->
            {fail, ["BACKUP_MANIFEST=FAIL reason=", flat_reason(Reason)]};
        Class:Reason ->
            {fail, ["BACKUP_MANIFEST=FAIL reason=", flat_reason({Class, Reason})]}
    end.

check_completion_fields(M) ->
    HasMv = maps:is_key(<<"manifest_version">>, M),
    HasStatus = maps:is_key(<<"status">>, M),
    HasCompleted = maps:is_key(<<"completed">>, M),
    case {HasMv, HasStatus, HasCompleted} of
        {false, false, false} ->
            {true, none};
        _ ->
            case maps:get(<<"manifest_version">>, M, undefined) of
                V when is_integer(V), V =:= ?MANIFEST_VERSION -> ok;
                _ -> fail(verify_fail, <<"manifest_version_unsupported">>)
            end,
            case maps:get(<<"status">>, M, undefined) of
                <<"complete">> -> ok;
                _ -> fail(verify_fail, <<"manifest_status_not_complete">>)
            end,
            case maps:get(<<"completed">>, M, undefined) of
                true -> ok;
                _ -> fail(verify_fail, <<"manifest_not_completed">>)
            end,
            {false, none}
    end.

require_string(M, Key) ->
    case maps:get(Key, M, undefined) of
        B when is_binary(B), byte_size(B) > 0 -> B;
        _ -> fail(verify_fail, ["manifest_field_invalid:", Key])
    end.

require_version(M, Key) ->
    case maps:get(Key, M, undefined) of
        N when is_integer(N), N >= 0 -> N;
        _ -> fail(verify_fail, ["manifest_machine_version_invalid:", Key])
    end.

require_int(M, Key) ->
    case maps:get(Key, M, undefined) of
        N when is_integer(N), N >= 0 -> N;
        _ -> fail(verify_fail, ["manifest_field_invalid:", Key])
    end.

validate_entry(E) when is_map(E) ->
    Path =
        case maps:get(<<"path">>, E, undefined) of
            P when is_binary(P), byte_size(P) > 0, byte_size(P) =< 4096 ->
                case safe_relative_path(P) of
                    true -> P;
                    false -> fail(verify_fail, ["manifest_entry_path_invalid:", printable_path(P)])
                end;
            _ ->
                fail(verify_fail, <<"manifest_entry_path_invalid">>)
        end,
    Size =
        case maps:get(<<"size">>, E, undefined) of
            S when is_integer(S), S >= 0 -> S;
            _ -> fail(verify_fail, ["manifest_entry_size_invalid:", printable_path(Path)])
        end,
    Sha =
        case maps:get(<<"sha256">>, E, undefined) of
            H when is_binary(H), byte_size(H) =:= 64 ->
                case is_lower_hex(H) of
                    true -> H;
                    false -> fail(verify_fail, ["manifest_entry_sha256_invalid:", printable_path(Path)])
                end;
            _ ->
                fail(verify_fail, ["manifest_entry_sha256_invalid:", printable_path(Path)])
        end,
    {Path, Size, Sha};
validate_entry(_) ->
    fail(verify_fail, <<"manifest_entry_not_a_map">>).

safe_relative_path(P) ->
    case binary:match(P, <<0>>) of
        nomatch ->
            Parts = binary:split(P, <<"/">>, [global]),
            Parts =/= [] andalso
                lists:all(
                    fun(S) -> S =/= <<>> andalso S =/= <<".">> andalso S =/= <<"..">> end,
                    Parts
                ) andalso binary:first(P) =/= $/;
        _ ->
            false
    end.

is_lower_hex(Bin) ->
    lists:all(
        fun(C) -> (C >= $0 andalso C =< $9) orelse (C >= $a andalso C =< $f) end,
        binary_to_list(Bin)
    ).

%% ---------------------------------------------------------------------------
%% fingerprint / verify-baseline（S6 升级后写入守卫）
%% 判据：Journal 业务写入指纹（journal_business_log_v1）
%%   只读扫描 <data_dir>/ra 下全部 Ra WAL 与 segment 日志条目，按 idx 去重，过滤
%%   Ra/后台内部条目（noop / machine_version / group_control_ready /
%%   due_recipient_hints / complete_recipient_hint），对其余 $usr 业务条目
%%   （append 事件与业务变更命令）计算 sha256 聚合指纹与条数。
%%   原因：V5.2 真实沙箱实测全量文件 sha256 会被后台内部条目（每 5s due_recipient_hints
%%   等）与 ra/meta.dets 瞬时改写触发假阳性；业务日志指纹在无业务写入时保持稳定，
%%   并在 append/业务命令到来时必然变化（fail-closed）。
%% ---------------------------------------------------------------------------
-define(BASELINE_CRITERION, <<"journal_business_log_v1">>).

run_fingerprint(DataDir, BaselinePath, UpgradeBackup, Stamp, RaEbin) ->
    try
        ok = ensure_dir_readable(DataDir),
        AbsData = filename:absname(DataDir),
        AbsBaseline = filename:absname(BaselinePath),
        case lists:prefix(AbsData ++ "/", AbsBaseline) of
            true -> fail(baseline_invalid, <<"baseline_inside_data_dir">>);
            false -> ok
        end,
        Info = collect_business_log(DataDir, RaEbin),
        Manifest = #{
            <<"manifest_version">> => 1,
            <<"kind">> => <<"postupgrade-baseline">>,
            <<"criterion">> => ?BASELINE_CRITERION,
            <<"created_at_utc">> => unicode:characters_to_binary(Stamp),
            <<"source_dir">> => unicode:characters_to_binary(DataDir),
            <<"upgrade_backup">> => unicode:characters_to_binary(UpgradeBackup),
            <<"business_entry_count">> => maps:get(count, Info),
            <<"business_log_sha256">> => maps:get(sha256, Info),
            <<"ignored_internal_entry_count">> => maps:get(ignored, Info),
            <<"max_log_index">> => maps:get(max_index, Info)
        },
        Json = render_baseline(Manifest),
        ok = filelib:ensure_dir(BaselinePath),
        Tmp = BaselinePath ++ ".tmp",
        ok = file:write_file(Tmp, Json),
        ok = file:rename(Tmp, BaselinePath),
        {ok, io_lib:format(
            "POSTUPGRADE_BASELINE_WRITE=ok path=~s business_entries=~p business_log_sha256=~s ignored_internal=~p max_log_index=~p",
            [BaselinePath, maps:get(count, Info), maps:get(sha256, Info),
             maps:get(ignored, Info), maps:get(max_index, Info)])}
    catch
        throw:{baseline_invalid, Reason} ->
            {fail, ["POSTUPGRADE_BASELINE_WRITE=FAIL reason=", flat_reason(Reason)]};
        throw:{verify_fail, Reason} ->
            {fail, ["POSTUPGRADE_BASELINE_WRITE=FAIL reason=", flat_reason(Reason)]};
        Class:Reason2 ->
            {fail, ["POSTUPGRADE_BASELINE_WRITE=FAIL reason=", flat_reason({Class, Reason2})]}
    end.

render_baseline(M) ->
    iolist_to_binary([
        "{\n",
        "  \"manifest_version\": ", integer_to_list(maps:get(<<"manifest_version">>, M)), ",\n",
        "  \"kind\": \"postupgrade-baseline\",\n",
        "  \"criterion\": \"", maps:get(<<"criterion">>, M), "\",\n",
        "  \"created_at_utc\": ", json_string(maps:get(<<"created_at_utc">>, M)), ",\n",
        "  \"source_dir\": ", json_string(maps:get(<<"source_dir">>, M)), ",\n",
        "  \"upgrade_backup\": ", json_string(maps:get(<<"upgrade_backup">>, M)), ",\n",
        "  \"business_entry_count\": ", integer_to_list(maps:get(<<"business_entry_count">>, M)), ",\n",
        "  \"business_log_sha256\": \"", maps:get(<<"business_log_sha256">>, M), "\",\n",
        "  \"ignored_internal_entry_count\": ", integer_to_list(maps:get(<<"ignored_internal_entry_count">>, M)), ",\n",
        "  \"max_log_index\": ", integer_to_list(maps:get(<<"max_log_index">>, M)), "\n",
        "}\n"
    ]).

run_verify_baseline(DataDir, BaselinePath, RaEbin) ->
    try
        ok = ensure_dir_readable(DataDir),
        Bin =
            case file:read_file(BaselinePath) of
                {ok, B} -> B;
                {error, enoent} -> fail(baseline_invalid, <<"baseline_missing">>);
                {error, R} -> fail(baseline_invalid, ["baseline_unreadable:", atom_to_list(R)])
            end,
        M =
            try json:decode(Bin) of
                Map when is_map(Map) -> Map;
                _ -> fail(baseline_invalid, <<"baseline_not_a_map">>)
            catch
                throw:{baseline_invalid, _} = Thrown -> throw(Thrown);
                _:_ -> fail(baseline_invalid, <<"baseline_unparsable">>)
            end,
        case maps:get(<<"kind">>, M, undefined) of
            <<"postupgrade-baseline">> -> ok;
            _ -> fail(baseline_invalid, <<"baseline_kind_invalid">>)
        end,
        case maps:get(<<"manifest_version">>, M, undefined) of
            V when is_integer(V), V =:= 1 -> ok;
            _ -> fail(baseline_invalid, <<"baseline_version_unsupported">>)
        end,
        case maps:get(<<"criterion">>, M, undefined) of
            ?BASELINE_CRITERION -> ok;
            _ -> fail(baseline_invalid, <<"baseline_criterion_unsupported">>)
        end,
        SourceDir =
            case maps:get(<<"source_dir">>, M, undefined) of
                S when is_binary(S), byte_size(S) > 0 -> S;
                _ -> fail(baseline_invalid, <<"baseline_source_dir_invalid">>)
            end,
        case SourceDir =:= unicode:characters_to_binary(DataDir) of
            true -> ok;
            false -> fail(baseline_invalid, <<"baseline_source_dir_mismatch">>)
        end,
        BaseCount =
            case maps:get(<<"business_entry_count">>, M, undefined) of
                C when is_integer(C), C >= 0 -> C;
                _ -> fail(baseline_invalid, <<"baseline_count_invalid">>)
            end,
        BaseSha =
            case maps:get(<<"business_log_sha256">>, M, undefined) of
                H when is_binary(H), byte_size(H) =:= 64 ->
                    case is_lower_hex(H) of
                        true -> H;
                        false -> fail(baseline_invalid, <<"baseline_sha_invalid">>)
                    end;
                _ -> fail(baseline_invalid, <<"baseline_sha_invalid">>)
            end,
        Info = collect_business_log(DataDir, RaEbin),
        CurCount = maps:get(count, Info),
        CurSha = maps:get(sha256, Info),
        Gap = maps:get(last_gap, Info),
        BaseMax = maps:get(<<"max_log_index">>, M, undefined),
        case CurCount =:= BaseCount andalso CurSha =:= BaseSha of
            true when Gap > 0 andalso (not is_integer(BaseMax) orelse Gap > BaseMax) ->
                fail(baseline_invalid, <<"new_compaction_gap">>);
            true ->
                {ok, io_lib:format(
                    "POSTUPGRADE_BASELINE=UNCHANGED business_entries=~p business_log_sha256=~s",
                    [CurCount, CurSha])};
            false ->
                {fail, io_lib:format(
                    "POSTUPGRADE_BASELINE=CHANGED reason=business_log_changed baseline_entries=~p current_entries=~p baseline_sha256=~s current_sha256=~s max_log_index=~p",
                    [BaseCount, CurCount, BaseSha, CurSha, maps:get(max_index, Info)])}
        end
    catch
        throw:{baseline_invalid, Reason} ->
            {fail, ["POSTUPGRADE_BASELINE=INVALID reason=", flat_reason(Reason)]};
        throw:{verify_fail, Reason} ->
            {fail, ["POSTUPGRADE_BASELINE=INVALID reason=", flat_reason(Reason)]};
        Class:Reason2 ->
            {fail, ["POSTUPGRADE_BASELINE=INVALID reason=", flat_reason({Class, Reason2})]}
    end.

collect_business_log(DataDir, RaEbin) ->
    Root = filename:join(DataDir, "ra"),
    WalFiles = lists:sort(filelib:wildcard(filename:join([Root, "**", "*.wal"]))),
    SegFiles = lists:sort(filelib:wildcard(filename:join([Root, "**", "*.segment"]))),
    WalEntries = lists:append([read_wal_with_retry(F, 5) || F <- WalFiles]),
    SegReads =
        case SegFiles of
            [] ->
                [];
            _ ->
                ok = ensure_ra_segment_module(RaEbin),
                [read_segment_with_retry(F, RaEbin, 5) || F <- SegFiles]
        end,
    Gaps = lists:foldl(fun({Member, Gap, _}, Acc) ->
        case Gap > 0 of
            true -> maps:update_with(Member, fun(V) -> max(V, Gap) end, Gap, Acc);
            false -> Acc
        end
    end, #{}, SegReads),
    maps:foreach(fun check_compacted_prefix/2, Gaps),
    All = WalEntries ++ lists:append([L || {_, _, L} <- SegReads]),
    {Map, MaxIdx} =
        lists:foldl(
            fun({Idx, Term, Entry}, {Acc, Max}) ->
                case maps:find(Idx, Acc) of
                    error ->
                        {Acc#{Idx => {Term, Entry}}, max(Max, Idx)};
                    {ok, {Term, Entry}} ->
                        {Acc, max(Max, Idx)};
                    {ok, _Other} ->
                        fail(baseline_invalid, {conflicting_log_entry, Idx})
                end
            end,
            {#{}, 0},
            All
        ),
    Entries = lists:sort([{Idx, Term, Entry} || {Idx, {Term, Entry}} <- maps:to_list(Map)]),
    Business = [E || {_Idx, _Term, Entry} = E <- Entries, is_business_entry(Entry)],
    Ignored = length(Entries) - length(Business),
    HashBin = crypto:hash(sha256, [term_to_binary(E) || E <- Business]),
    #{
        count => length(Business),
        sha256 => hex_bin(HashBin),
        ignored => Ignored,
        last_gap => lists:max([0 | maps:values(Gaps)]),
        max_index => MaxIdx
    }.

is_business_entry({'$usr', _Meta, Cmd}) ->
    not is_internal_cmd(Cmd);
is_business_entry({'$usr', _Meta, Cmd, _Reply}) ->
    not is_internal_cmd(Cmd);
is_business_entry(_) ->
    false.

is_internal_cmd(noop) -> true;
is_internal_cmd(group_control_ready) -> true;
is_internal_cmd({due_recipient_hints, _}) -> true;
is_internal_cmd({complete_recipient_hint, _, _}) -> true;
is_internal_cmd(_) -> false.

ensure_ra_segment_module(RaEbin) ->
    case is_list(RaEbin) andalso RaEbin =/= "" andalso filelib:is_dir(RaEbin) of
        false ->
            fail(baseline_invalid, <<"ra_ebin_unavailable">>);
        true ->
            _ = code:add_patha(RaEbin),
            case code:ensure_loaded(ra_log_segment) of
                {module, ra_log_segment} -> ok;
                _ -> fail(baseline_invalid, <<"ra_log_segment_unavailable">>)
            end
    end.

read_wal_with_retry(_File, 0) ->
    fail(baseline_invalid, <<"wal_read_failed">>);
read_wal_with_retry(File, Attempts) ->
    try
        parse_wal_file(File)
    catch
        throw:{wal_retry, Reason} ->
            case Attempts of
                1 -> fail(baseline_invalid, ["wal_read_failed:", atom_to_list(Reason)]);
                _ -> timer:sleep(100), read_wal_with_retry(File, Attempts - 1)
            end
    end.

parse_wal_file(File) ->
    case file:read_file(File) of
        {error, R} -> throw({wal_retry, R});
        {ok, <<"RAWA", 1:8, Data/binary>>} -> parse_wal_records(Data, []);
        {ok, <<"RAWA", V:8, _/binary>>} -> fail(baseline_invalid, {bad_wal_version, V});
        {ok, _} -> fail(baseline_invalid, bad_wal_header)
    end.

parse_wal_records(<<>>, Acc) ->
    lists:reverse(Acc);
parse_wal_records(<<0:1, 1:1, _Id:22, Crc:32/unsigned, EntryDataLen:32/unsigned,
                    Idx:64/unsigned, Term:64/unsigned,
                    EntryData:EntryDataLen/binary, Rest/binary>>, Acc) ->
    check_wal_crc(Crc, Idx, Term, EntryData),
    parse_wal_records(Rest, [{Idx, Term, binary_to_term(EntryData)} | Acc]);
parse_wal_records(<<0:1, 0:1, _Id:22, IdDataLen:16/unsigned, _IdData:IdDataLen/binary,
                    Crc:32/unsigned, EntryDataLen:32/unsigned,
                    Idx:64/unsigned, Term:64/unsigned,
                    EntryData:EntryDataLen/binary, Rest/binary>>, Acc)
    when EntryDataLen > 0 ->
    check_wal_crc(Crc, Idx, Term, EntryData),
    parse_wal_records(Rest, [{Idx, Term, binary_to_term(EntryData)} | Acc]);
parse_wal_records(Bin, Acc) ->
    case is_zero_padding(Bin) of
        true ->
            lists:reverse(Acc);
        false ->
            case byte_size(Bin) < 12 of
                true -> throw({wal_retry, truncated_tail});
                false -> fail(baseline_invalid, wal_corrupt_entry)
            end
    end.

check_wal_crc(Crc, Idx, Term, EntryData) ->
    case erlang:adler32(<<Idx:64/unsigned, Term:64/unsigned, EntryData/binary>>) of
        Crc -> ok;
        _ -> fail(baseline_invalid, {wal_crc_failed, Idx})
    end.

is_zero_padding(<<>>) -> true;
is_zero_padding(<<0, Rest/binary>>) -> is_zero_padding(Rest);
is_zero_padding(_) -> false.

%% ra_log_segment:dump/1 folds every logical index. After snapshot compaction
%% Ra 3.3.0 may instead store e.g. [0..51,66,105]. Decode only the complete
%% V2 index in that case, never stop at a hole or use unchecked read_sparse.
read_indexed_segment(File) ->
    #{file_type := regular, size := Size, num_entries := Count,
      ref := {_, {First, Last}}, max_count := Max} = ra_log_segment:info(File),
    Size = filelib:file_size(File),
    case Last - First + 1 > Count of
        false -> {ra_log_segment:dump(File), 0};
        true ->
            {ok, Fd} = file:open(File, [read, raw, binary]),
            try
                N = Max * 32,
                {ok, <<"RASG", 2:16, Max:16, Index:N/binary>>} = file:pread(Fd, 0, N + 8),
                {Runs, Gap} = segment_runs(Index, Count, N + 8, Size, [], 0),
                {ok, Seg} = ra_log_segment:open(File, #{mode => read}),
                try
                    {First, Last} = ra_log_segment:range(Seg),
                    Raw = lists:foldl(fun({From, To}, Acc) ->
                        ra_log_segment:fold(Seg, From, To, fun(B) -> B end,
                            fun(E, A) -> [E | A] end, Acc)
                    end, [], lists:reverse(Runs)),
                    Count = length(Raw),
                    false = ra_log_segment:is_modified(Seg),
                    {lists:reverse(Raw), Gap}
                after ra_log_segment:close(Seg) end
            after file:close(Fd) end
    end.

%% Ordered physical records, adjacent byte offsets and all-zero tail distinguish
%% real sparse ranges from a damaged index. CRC/EOF checks stay in Ra's fold/6.
segment_runs(Tail, 0, Size, Size, Runs, Gap) ->
    true = is_zero_padding(Tail),
    {Runs, Gap};
segment_runs(<<I:64, _:64, Offset:64, Len:32, _:32, Rest/binary>>, N, Offset, Size, Runs, Gap)
  when N > 0, Len > 0, Offset + Len =< Size ->
    {Next, Gap1} = case Runs of
        [] -> {[{I, I}], Gap};
        [{Start, Prev} | T] when I =:= Prev + 1 -> {[{Start, I} | T], Gap};
        [{_, Prev} | _] when I > Prev -> {[{I, I} | Runs], I - 1}
    end,
    segment_runs(Rest, N - 1, Offset + Len, Size, Next, Gap1).

%% A physical hole is admissible only below a complete, CRC-checked snapshot
%% of that member. Stream the RASN body once per affected UID, not per segment.
check_compacted_prefix(Member, LastGap) ->
    Paths = filelib:wildcard(filename:join([Member, "snapshots", "*", "snapshot.dat"])),
    File = lists:last(lists:sort(Paths)),
    {ok, #file_info{type = regular, size = Size}} = file:read_link_info(File),
    {ok, Fd} = file:open(File, [read, raw, binary]),
    try
        {ok, <<"RASN", 1, CRC:32, N:32>>} = file:read(Fd, 13),
        true = N > 0 andalso N =< 1048576 andalso Size > N + 13,
        {ok, Meta} = file:read(Fd, N),
        CRC = snapshot_crc(Fd, erlang:crc32(<<N:32, Meta/binary>>)),
        #{index := Idx, term := Term} = binary_to_term(Meta),
        true = is_integer(Idx) andalso Idx >= LastGap,
        Base = lists:flatten(io_lib:format("~16.16.0B_~16.16.0B", [Term, Idx])),
        Base = filename:basename(filename:dirname(File))
    after file:close(Fd) end.

snapshot_crc(Fd, CRC) ->
    case file:read(Fd, ?CHUNK) of
        {ok, Chunk} -> snapshot_crc(Fd, erlang:crc32(CRC, Chunk));
        eof -> CRC
    end.

read_segment_with_retry(_File, _RaEbin, 0) ->
    fail(baseline_invalid, <<"segment_read_failed">>);
read_segment_with_retry(File, RaEbin, Attempts) ->
    try
        {Raw, Gap} = read_indexed_segment(File),
        {filename:dirname(File), Gap, [{Idx, Term, binary_to_term(Bin)} || {Idx, Term, Bin} <- Raw]}
    catch
        throw:{baseline_invalid, _} = Thrown ->
            throw(Thrown);
        Class:Reason ->
            case Attempts of
                1 -> fail(baseline_invalid, {segment_read_failed, Class, Reason});
                _ -> timer:sleep(100), read_segment_with_retry(File, RaEbin, Attempts - 1)
            end
    end.

%% ---------------------------------------------------------------------------
%% sum
%% ---------------------------------------------------------------------------
run_sum(Dir) ->
    try
        ok = ensure_dir_readable(Dir),
        {ok, Files} = scan_files(Dir),
        Total = lists:foldl(fun({_Rel, _Abs, Size}, Acc) -> Acc + Size end, 0, Files),
        {ok, io_lib:format("BACKUP_MANIFEST_SUM=ok file_count=~p total_bytes=~p",
            [length(Files), Total])}
    catch
        throw:{verify_fail, Reason} ->
            {fail, ["BACKUP_MANIFEST_SUM=FAIL reason=", flat_reason(Reason)]};
        Class:Reason2 ->
            {fail, ["BACKUP_MANIFEST_SUM=FAIL reason=", flat_reason({Class, Reason2})]}
    end.

%% ---------------------------------------------------------------------------
%% 公共：目录枚举（排除顶层 preupgrade-manifest.json）、sha256、数字解析
%% ---------------------------------------------------------------------------
ensure_dir_readable(Dir) ->
    case file:read_link_info(Dir) of
        {ok, #file_info{type = directory}} -> ok;
        {ok, _} -> fail(verify_fail, <<"backup_dir_not_directory">>);
        {error, R} -> fail(verify_fail, ["backup_dir_unreadable:", atom_to_list(R)])
    end,
    case file:list_dir(Dir) of
        {ok, _} -> ok;
        {error, R2} -> fail(verify_fail, ["backup_dir_unreadable:", atom_to_list(R2)])
    end.

scan_files(Root) ->
    scan_files(Root, [<<?MANIFEST_NAME>>]).

scan_files(Root, Exclude) ->
    case scan_dir(Root, <<>>, Exclude) of
        {ok, Files} -> {ok, lists:sort(Files)};
        {error, Reason} -> fail(verify_fail, Reason)
    end.

scan_dir(Root, RelPrefix, Exclude) ->
    AbsDir =
        case RelPrefix of
            <<>> -> Root;
            _ -> filename:join(Root, binary_to_list(RelPrefix))
        end,
    case file:list_dir(AbsDir) of
        {ok, Entries} ->
            lists:foldl(
                fun(E, {ok, Acc}) ->
                    Rel =
                        case RelPrefix of
                            <<>> -> list_to_binary(E);
                            _ -> <<RelPrefix/binary, "/", (list_to_binary(E))/binary>>
                        end,
                    Abs = filename:join(AbsDir, E),
                    case file:read_link_info(Abs) of
                        {ok, #file_info{type = directory}} ->
                            case scan_dir(Root, Rel, Exclude) of
                                {ok, Sub} -> {ok, Acc ++ Sub};
                                {error, Reason} -> {error, Reason}
                            end;
                        {ok, #file_info{type = regular, size = Size}} ->
                            case lists:member(Rel, Exclude) of
                                true -> {ok, Acc};
                                false -> {ok, [{Rel, Abs, Size} | Acc]}
                            end;
                        {ok, _} ->
                            {error, ["unsupported_entry:", printable_path(Rel)]};
                        {error, Reason} ->
                            {error, ["entry_unreadable:", printable_path(Rel), ":", atom_to_list(Reason)]}
                    end;
                   (_, Err) ->
                        Err
                end,
                {ok, []},
                Entries
            );
        {error, Reason} ->
            {error, ["dir_unreadable:", printable_path(RelPrefix), ":", atom_to_list(Reason)]}
    end.

sha256_file(Path) ->
    case file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try
                Ctx = sha_loop(Fd, crypto:hash_init(sha256)),
                {ok, hex_bin(crypto:hash_final(Ctx))}
            after
                ok = file:close(Fd)
            end;
        {error, R} ->
            fail(verify_fail, ["file_open_failed:", atom_to_list(R)])
    end.

sha_loop(Fd, Ctx) ->
    case file:read(Fd, ?CHUNK) of
        {ok, Chunk} -> sha_loop(Fd, crypto:hash_update(Ctx, Chunk));
        eof -> Ctx;
        {error, R} -> fail(verify_fail, ["file_read_failed:", atom_to_list(R)])
    end.

hex_bin(Bin) ->
    list_to_binary(
        lists:flatmap(
            fun(C) ->
                [hex_digit(C bsr 4), hex_digit(C band 15)]
            end,
            binary_to_list(Bin)
        )
    ).

parse_version(Raw, Field) when is_list(Raw) ->
    case parse_nonneg_int(Raw, Field) of
        {ok, N} -> {ok, N};
        _ -> fail(write_fail, ["invalid_machine_version:", atom_to_list(Field)])
    end;
parse_version(_, Field) ->
    fail(write_fail, ["invalid_machine_version:", atom_to_list(Field)]).

parse_nonneg_int(S, Field) when is_binary(S) ->
    parse_nonneg_int(binary_to_list(S), Field);
parse_nonneg_int(S, Field) when is_list(S) ->
    case S =/= [] andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, S) of
        true -> {ok, list_to_integer(S)};
        false -> fail(write_fail, ["invalid_integer:", atom_to_list(Field)])
    end.

flat_reason(T) when is_binary(T) -> T;
flat_reason(T) when is_atom(T) -> atom_to_binary(T);
flat_reason(T) when is_integer(T) -> integer_to_binary(T);
flat_reason(T) when is_list(T) ->
    case is_charlist(T) of
        true -> unicode:characters_to_binary(T);
        false -> iolist_to_binary([flat_part(X) || X <- T])
    end;
flat_reason(T) when is_tuple(T) ->
    iolist_to_binary([flat_part(X) || X <- tuple_to_list(T)]).

flat_part(T) when is_binary(T) -> T;
flat_part(T) when is_atom(T) -> atom_to_binary(T);
flat_part(T) when is_integer(T) -> integer_to_binary(T);
flat_part(T) when is_list(T) ->
    case is_charlist(T) of
        true -> unicode:characters_to_binary(T);
        false -> flat_reason(T)
    end;
flat_part(T) when is_tuple(T) -> flat_reason(T);
flat_part(_) -> <<"?">>.

is_charlist([H | _]) when is_integer(H) -> true;
is_charlist(_) -> false.

printable_path(Bin) ->
    << <<(if C >= 32 andalso C =< 126 andalso C =/= $  -> C; true -> $? end)>> || <<C>> <= Bin >>.

fail(Tag, Reason) ->
    throw({Tag, Reason}).

%% ---------------------------------------------------------------------------
%% --self-test：生成、校验、拒绝矩阵（真实文件与真实 sha256）
%% ---------------------------------------------------------------------------
self_test() ->
    Root = filename:join([os:getenv("TMPDIR", "/tmp"), "imboy-backup-manifest-" ++ os:getpid()]),
    ok = filelib:ensure_dir(filename:join([Root, "x"])),
    Base = filename:join(Root, "base"),
    write_fixture_files(Base),
    WriteOut = run_write(Base, "/var/lib/imboy/journal", "/usr/local/imboy-release",
        "20261216T000000Z", "58", "60", "3"),
    {ok, WriteLine} = WriteOut,
    WriteOk = string:find(binary_to_list(iolist_to_binary(WriteLine)),
        "file_count=3 total_bytes=19") =/= nomatch,
    Cases0 = [
        {"write_counts_and_sum", WriteOk, true},
        {"verify_new_ok", verify_status(Base, <<"/var/lib/imboy/journal">>),
            {ok, <<"compat=none">>}},
        {"verify_source_mismatch", verify_status(Base, <<"/other">>),
            {fail, <<"manifest_source_dir_mismatch">>}},
        {"sum_matches", {ok, <<"total_bytes=19">>} =/= none andalso sum_contains(Base, "total_bytes=19"), true},
        {"sum_large_int", sum_sizes([4294967296, 1073741824, 1]), 5368709121}
    ],
    %% 篡改内容（同大小）：sha256 不符拒绝。
    Tamper = copy_dir(Base, filename:join(Root, "tamper")),
    ok = file:write_file(filename:join([Tamper, "sub", "b.txt"]), <<"WORLD!!">>),
    %% 文件缺失拒绝。
    Missing = copy_dir(Base, filename:join(Root, "missing")),
    ok = file:delete(filename:join([Missing, "sub", "b.txt"])),
    %% 多余文件拒绝。
    Extra = copy_dir(Base, filename:join(Root, "extra")),
    ok = file:write_file(filename:join(Extra, "extra.txt"), <<"x">>),
    %% 清单截断/损坏拒绝。
    Corrupt = copy_dir(Base, filename:join(Root, "corrupt")),
    ok = file:write_file(filename:join(Corrupt, ?MANIFEST_NAME), <<"{not json">>),
    %% 旧版清单（无 manifest_version/status/completed）+ total_bytes=0：全量 sha 校验通过则兼容。
    LegacyZero = copy_dir(Base, filename:join(Root, "legacy-zero")),
    rewrite_manifest(LegacyZero, fun(M) ->
        M2 = maps:without([<<"manifest_version">>, <<"status">>, <<"completed">>], M),
        M2#{<<"total_bytes">> => 0}
    end),
    %% 新版清单 total_bytes=0：拒绝。
    NewZero = copy_dir(Base, filename:join(Root, "new-zero")),
    rewrite_manifest(NewZero, fun(M) -> M#{<<"total_bytes">> => 0} end),
    %% 旧版非零 total_bytes 与 entries 不等：拒绝。
    LegacyBadTotal = copy_dir(Base, filename:join(Root, "legacy-bad-total")),
    rewrite_manifest(LegacyBadTotal, fun(M) ->
        M2 = maps:without([<<"manifest_version">>, <<"status">>, <<"completed">>], M),
        M2#{<<"total_bytes">> => 7}
    end),
    %% 新版 status 非 complete：拒绝。
    Incomplete = copy_dir(Base, filename:join(Root, "incomplete")),
    rewrite_manifest(Incomplete, fun(M) -> M#{<<"status">> => <<"started">>} end),
    %% S6：升级后基线指纹（journal_business_log_v1：过滤内部条目，仅业务写入）。
    EvA = #{event_id => <<"evt-a">>, idempotency_key => <<"evt-a-idem">>,
            partition_key => <<"pk">>, schema_version => 1,
            event_type => <<"s6.test">>, payload => <<"payload-a">>},
    EvB = EvA#{event_id => <<"evt-b">>, idempotency_key => <<"evt-b-idem">>,
               payload => <<"payload-b">>},
    InitialEntries = [
        {1, 1, {noop, #{}, 60}},
        {2, 1, {'$usr', #{ts => 1}, group_control_ready, await_consensus}},
        {3, 1, {'$usr', #{ts => 2}, {due_recipient_hints, 64}, await_consensus}},
        {4, 1, {'$usr', #{ts => 3}, {append, EvA}, await_consensus}}
    ],
    WalRel = filename:join(["ra", "wal", "0000000000000001.wal"]),
    MakeBase =
        fun(Name) ->
            D = filename:join(Root, Name),
            ok = write_wal_file(filename:join(D, WalRel), InitialEntries),
            B = D ++ ".baseline.json",
            {ok, _} = run_fingerprint(D, B,
                "/var/lib/imboy/journal.preupgrade-20261216T000000Z", "20261216T000000Z", undefined),
            {D, B}
        end,
    MakeMutated =
        fun(Name, FinalEntries) ->
            {D, B} = MakeBase(Name),
            ok = write_wal_file(filename:join(D, WalRel), FinalEntries),
            {D, B}
        end,
    FpOk = filename:join(Root, "fp-ok"),
    ok = write_wal_file(filename:join(FpOk, WalRel), InitialEntries),
    FpOkBase = FpOk ++ ".baseline.json",
    {ok, FpWriteLine} = run_fingerprint(FpOk, FpOkBase,
        "/var/lib/imboy/journal.preupgrade-20261216T000000Z", "20261216T000000Z", undefined),
    FpWriteStr = binary_to_list(iolist_to_binary(FpWriteLine)),
    FpWriteOk = string:find(FpWriteStr, "POSTUPGRADE_BASELINE_WRITE=ok") =/= nomatch
        andalso string:find(FpWriteStr, "business_entries=1") =/= nomatch,
    {FpInternal, FpInternalB} = MakeMutated("fp-internal",
        InitialEntries ++ [
            {5, 1, {'$usr', #{ts => 4}, {due_recipient_hints, 64}, await_consensus}},
            {6, 1, {'$usr', #{ts => 5}, group_control_ready, await_consensus}},
            {7, 1, {noop, #{}, 60}}
        ]),
    {FpBusiness, FpBusinessB} = MakeMutated("fp-business",
        InitialEntries ++ [
            {5, 1, {'$usr', #{ts => 4}, {append, EvB}, await_consensus}}
        ]),
    {FpTamper, FpTamperB} = MakeMutated("fp-tamper",
        [
            {1, 1, {noop, #{}, 60}},
            {2, 1, {'$usr', #{ts => 1}, group_control_ready, await_consensus}},
            {3, 1, {'$usr', #{ts => 2}, {due_recipient_hints, 64}, await_consensus}},
            {4, 1, {'$usr', #{ts => 3}, {append, EvA#{payload => <<"payload-tampered">>}}, await_consensus}}
        ]),
    {FpCorrupt, FpCorruptB} = MakeBase("fp-corrupt"),
    ok = file:write_file(FpCorruptB, <<"{bad">>),
    {FpMissing, FpMissingB} = MakeBase("fp-missing"),
    ok = file:delete(FpMissingB),
    {FpSource, FpSourceB} = MakeBase("fp-source"),
    rewrite_baseline(FpSourceB, fun(M) -> M#{<<"source_dir">> => <<"/other/place">>} end),
    {FpCriterion, FpCriterionB} = MakeBase("fp-criterion"),
    rewrite_baseline(FpCriterionB, fun(M) -> M#{<<"criterion">> => <<"legacy_file_sha_v1">>} end),
    FpInsideStatus =
        case run_fingerprint(FpOk, filename:join(FpOk, "inside.json"), "/x", "20261216T000000Z", undefined) of
            {fail, IL} ->
                case binary:match(iolist_to_binary(IL), <<"baseline_inside_data_dir">>) of
                    {_, _} -> <<"baseline_inside_data_dir">>;
                    nomatch -> <<"other">>
                end;
            _ ->
                <<"unexpected">>
        end,
    Cases = Cases0 ++ [
        {"fingerprint_write_ok", FpWriteOk, true},
        {"baseline_unchanged", baseline_status(FpOk, FpOkBase, undefined), {ok, <<"unchanged">>}},
        {"baseline_internal_drift_unchanged", baseline_status(FpInternal, FpInternalB, undefined),
            {ok, <<"unchanged">>}},
        {"baseline_business_write_changed", baseline_status(FpBusiness, FpBusinessB, undefined),
            {changed, <<"business_log_changed">>}},
        {"baseline_business_content_changed", baseline_status(FpTamper, FpTamperB, undefined),
            {changed, <<"business_log_changed">>}},
        {"baseline_corrupt_invalid", baseline_status(FpCorrupt, FpCorruptB, undefined),
            {invalid, <<"baseline_unparsable">>}},
        {"baseline_absent_invalid", baseline_status(FpMissing, FpMissingB, undefined),
            {invalid, <<"baseline_missing">>}},
        {"baseline_source_mismatch_invalid", baseline_status(FpSource, FpSourceB, undefined),
            {invalid, <<"baseline_source_dir_mismatch">>}},
        {"baseline_criterion_unsupported", baseline_status(FpCriterion, FpCriterionB, undefined),
            {invalid, <<"baseline_criterion_unsupported">>}},
        {"baseline_inside_data_dir_refused", FpInsideStatus, <<"baseline_inside_data_dir">>},
        {"verify_tampered_sha", verify_status(Tamper, undefined),
            {fail, <<"backup_file_sha256_mismatch">>}},
        {"verify_missing_file", verify_status(Missing, undefined),
            {fail, <<"backup_file_missing">>}},
        {"verify_extra_file", verify_status(Extra, undefined),
            {fail, <<"backup_file_extra">>}},
        {"verify_corrupt_manifest", verify_status(Corrupt, undefined),
            {fail, <<"manifest_unparsable">>}},
        {"verify_legacy_total_zero_compat", verify_status(LegacyZero, undefined),
            {ok, <<"compat=legacy_total_bytes_zero">>}},
        {"verify_new_total_zero_refused", verify_status(NewZero, undefined),
            {fail, <<"manifest_total_bytes_mismatch">>}},
        {"verify_legacy_bad_total_refused", verify_status(LegacyBadTotal, undefined),
            {fail, <<"manifest_total_bytes_mismatch">>}},
        {"verify_incomplete_status_refused", verify_status(Incomplete, undefined),
            {fail, <<"manifest_status_not_complete">>}}
    ],
    Failed = [{N, Got, Expect} || {N, Got, Expect} <- Cases, Got =/= Expect],
    rm_rf(Root),
    Failed.

write_fixture_files(Dir) ->
    ok = filelib:ensure_dir(filename:join([Dir, "sub", "x"])),
    ok = file:write_file(filename:join(Dir, "a.txt"), <<"hello">>),
    ok = file:write_file(filename:join([Dir, "sub", "b.txt"]), <<"world!!">>),
    ok = file:write_file(filename:join([Dir, "c.bin"]), <<1, 2, 3, 4, 5, 6, 7>>),
    ok.

verify_status(Dir, ExpectedSource) ->
    R =
        case ExpectedSource of
            undefined -> run_verify(Dir, undefined);
            _ -> run_verify(Dir, binary_to_list(ExpectedSource))
        end,
    case R of
        {ok, Line} ->
            Bin = iolist_to_binary(Line),
            case binary:match(Bin, <<"compat=none">>) of
                {_, _} -> {ok, <<"compat=none">>};
                nomatch ->
                    case binary:match(Bin, <<"compat=legacy_total_bytes_zero">>) of
                        {_, _} -> {ok, <<"compat=legacy_total_bytes_zero">>};
                        nomatch -> {ok, Bin}
                    end
            end;
        {fail, Line} ->
            Bin2 = iolist_to_binary(Line),
            Reason =
                case binary:split(Bin2, <<"reason=">>) of
                    [_, Rest] ->
                        [First | _] = binary:split(Rest, <<":">>),
                        First;
                    _ -> Bin2
                end,
            {fail, Reason}
    end.

baseline_status(Dir, Path, RaEbin) ->
    case run_verify_baseline(Dir, Path, RaEbin) of
        {ok, Line} ->
            Bin = iolist_to_binary(Line),
            case binary:match(Bin, <<"POSTUPGRADE_BASELINE=UNCHANGED">>) of
                {_, _} -> {ok, <<"unchanged">>};
                nomatch -> {ok, Bin}
            end;
        {fail, Line} ->
            Bin2 = iolist_to_binary(Line),
            {Status, Rest} =
                case binary:match(Bin2, <<"POSTUPGRADE_BASELINE=CHANGED reason=">>) of
                    {Pos, Len} ->
                        {changed, binary:part(Bin2, Pos + Len, byte_size(Bin2) - Pos - Len)};
                    nomatch ->
                        case binary:match(Bin2, <<"POSTUPGRADE_BASELINE=INVALID reason=">>) of
                            {Pos2, Len2} ->
                                {invalid, binary:part(Bin2, Pos2 + Len2, byte_size(Bin2) - Pos2 - Len2)};
                            nomatch ->
                                {invalid, Bin2}
                        end
                end,
            [First | _] = binary:split(Rest, <<" ">>),
            {Status, First}
    end.

write_wal_file(Path, Entries) ->
    ok = filelib:ensure_dir(Path),
    Records = [wal_record(I, T, E) || {I, T, E} <- Entries],
    file:write_file(Path, [<<"RAWA", 1:8>> | Records]).

wal_record(Idx, Term, Entry) ->
    Data = term_to_binary(Entry),
    Crc = erlang:adler32(<<Idx:64/unsigned, Term:64/unsigned, Data/binary>>),
    <<0:1, 1:1, 0:22, Crc:32/unsigned, (byte_size(Data)):32/unsigned,
      Idx:64/unsigned, Term:64/unsigned, Data/binary>>.

rewrite_baseline(Path, Fun) ->
    {ok, Bin} = file:read_file(Path),
    M = json:decode(Bin),
    M2 = Fun(M),
    file:write_file(Path, json:encode(M2)).

sum_contains(Dir, Want) ->
    case run_sum(Dir) of
        {ok, Line} ->
            binary:match(iolist_to_binary(Line), list_to_binary(Want)) =/= nomatch;
        _ ->
            false
    end.

sum_sizes(Sizes) ->
    lists:foldl(fun(S, Acc) -> Acc + S end, 0, Sizes).

rewrite_manifest(Dir, Fun) ->
    P = filename:join(Dir, ?MANIFEST_NAME),
    {ok, Bin} = file:read_file(P),
    M = json:decode(Bin),
    M2 = Fun(M),
    Out = render_generic_json(M2),
    ok = file:write_file(P, Out).

%% self-test 用：把 map 编成 JSON（json:encode 返回 iodata，键为 binary）。
render_generic_json(M) ->
    iolist_to_binary(json:encode(M)).

copy_dir(Src, Dst) ->
    ok = rm_rf_dir(Dst),
    ok = copy_tree(Src, Dst),
    Dst.

copy_tree(Src, Dst) ->
    case file:list_dir(Src) of
        {ok, Entries} ->
            ok = filelib:ensure_dir(filename:join(Dst, "x")),
            lists:foreach(
                fun(E) ->
                    SP = filename:join(Src, E),
                    DP = filename:join(Dst, E),
                    case filelib:is_dir(SP) of
                        true ->
                            ok = copy_tree(SP, DP);
                        false ->
                            {ok, Bin} = file:read_file(SP),
                            ok = file:write_file(DP, Bin)
                    end
                end,
                Entries),
            ok;
        {error, _} ->
            ok
    end.

rm_rf_dir(Dir) ->
    case file:list_dir(Dir) of
        {ok, Entries} ->
            lists:foreach(
                fun(E) ->
                    P = filename:join(Dir, E),
                    case filelib:is_dir(P) of
                        true -> rm_rf_dir(P);
                        false -> ok = file:delete(P)
                    end
                end,
                Entries),
            file:del_dir(Dir);
        {error, _} ->
            ok
    end,
    ok.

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
