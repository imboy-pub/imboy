-module(imboy_journal_rekey_guard).
-moduledoc """
Journal 打开前的 rekey-txn 只读启动守卫（IMBOY-PG30-V5 A4）。

与 A2 重签工具 `scripts/release/journal_node_rekey.escript` 及 imboy-journal/tools
副本对「未完成事务」的结构性判定同义，三处实现必须一致。调用方
（`imboy_app:start/2`）须把它排在数据库迁移之前：拒绝启动时不先改动 schema，
防止节点带着半迁移身份打开 Journal。
""".

-export([guard/0]).
%% 纯判定器，导出供 EUnit 直调（test/lib/imboy_journal_rekey_guard_tests）。
-export([hits/2]).

-define(TXN_DIR, "rekey-txn").
-define(DEFAULT_DATA_DIR, "data/imboy_journal").

%% @doc `<journal_data_dir>/rekey-txn/` 的只读判定：
%%   * 目录不存在 → 无事务（含「Journal 尚未初始化」的正常首启路径）；
%%   * 存在任何不可解析 / 非 map / `state` ≠ `complete` 的 *.json → 未完成或损坏；
%%   * 存在任何 `*.backup` 条目 → 未完成；
%%   * 存在 `lock` → 未完成（不论持有者）。
%% 命中即拒绝启动并打出目录、命中文件与处置提示；目录不可读等异常按
%% fail-closed 处理。守卫只读：不创建、不写、不清理任何文件。
-spec guard() -> ok.
guard() ->
    case imboy_journal_boot:mode() of
        %% 独立 Journal：本节点不打开任何 Journal 数据目录，没有可守的
        %% rekey-txn；该守卫属于持有 Journal 的节点。
        remote -> ok;
        local -> guard_local()
    end.

guard_local() ->
    %% 先加载 imboy_journal：OTP 只在应用加载时把 sys.config 的 env 应用到
    %% application:get_env；未加载就读 env 会拿到缺省相对路径，守卫会检查错目录。
    ok = ensure_journal_loaded(),
    DataDir = application:get_env(imboy_journal, data_dir, ?DEFAULT_DATA_DIR),
    TxnDir = filename:join(DataDir, ?TXN_DIR),
    case file:list_dir(TxnDir) of
        {error, enoent} ->
            %% 无事务目录：Journal 未初始化或没有进行中的重签——正常路径。
            ok;
        {error, Reason} ->
            refuse(TxnDir, {txn_dir_unreadable, TxnDir, Reason}, unreadable);
        {ok, Entries} ->
            guard_entries(TxnDir, Entries)
    end.

guard_entries(TxnDir, Entries) ->
    case hits(TxnDir, Entries) of
        [] -> ok;
        Hits -> refuse(TxnDir, {unfinished_txn, TxnDir, Hits}, unfinished)
    end.

ensure_journal_loaded() ->
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok;
        %% 加载失败由随后的 imboy_journal_boot:start_journal/0 报 journal_load_failed；守卫只负责
        %% 在能读到的配置上做 fail-closed 检查，不掩盖真实加载错误。
        {error, _} -> ok
    end.

refuse(TxnDir, Detail, Kind) ->
    logger:error(
        "[imboy] journal rekey guard refused startup: ~tp in ~ts (~ts). "
        "Resume or inspect the transaction with: "
        "escript scripts/release/journal_node_rekey.escript resume ~ts",
        [Detail, TxnDir, refuse_reason(Kind), filename:dirname(TxnDir)]
    ),
    erlang:error({journal_rekey_txn_guard, Detail}).

refuse_reason(unreadable) ->
    "cannot prove the absence of an unfinished journal rekey transaction";
refuse_reason(unfinished) ->
    "opening the Journal with an unfinished rekey could fork or corrupt the transaction".

%% 纯判定：条目列表 → 未完成事务命中清单（重签工具同义实现）。
-spec hits(file:filename_all(), [string()]) ->
    [{atom(), string()} | {txn_state, string(), binary()} | {txn_unreadable, string(), term()}].
hits(TxnDir, Entries) ->
    LockHits = [{lock_found, E} || E <- Entries, is_lock_entry(E)],
    BackupHits = [{backup_found, E} || E <- Entries, is_backup_entry(E)],
    LockHits ++ BackupHits ++ incomplete_txns(TxnDir, Entries).

is_lock_entry(E) -> E =:= "lock".
is_backup_entry(E) -> lists:suffix(".backup", E).

incomplete_txns(TxnDir, Entries) ->
    lists:filtermap(fun(E) -> incomplete_txn(TxnDir, E) end, Entries).

incomplete_txn(TxnDir, E) ->
    case lists:suffix(".json", E) of
        false ->
            false;
        true ->
            case txn_verdict(TxnDir, E) of
                none -> false;
                Hit -> {true, Hit}
            end
    end.

txn_verdict(TxnDir, E) ->
    case file:read_file(filename:join(TxnDir, E)) of
        {ok, Bin} ->
            try json:decode(Bin) of
                #{<<"state">> := <<"complete">>} -> none;
                #{<<"state">> := OtherState} -> {txn_state, E, OtherState};
                Decoded when is_map(Decoded) -> {txn_missing_state, E};
                _NotMap -> {txn_not_map, E}
            catch
                _Class:_Reason -> {txn_unparseable, E}
            end;
        {error, Reason} ->
            {txn_unreadable, E, Reason}
    end.
