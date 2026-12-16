-module(imboy_journal_boot).
-moduledoc """
Journal 装配与健康（IMBOY-PG30 拆分，2026-12-16，自 imboy_app 迁出）。

start_journal/0 在 rekey 守卫与迁移之后拉起 Journal 应用（OTP 28+
原生 json / Ra 拓扑校验在应用启动内完成）；validate_journal_runtime_config/0
是 sys.config 的 mode/data_dir/三成员拓扑 fail-fast 校验，发布脚本
（scripts/release/validate_boot_config.escript）按同判口径独立实现；
journal_ready/0 供 imboy_app:readiness/0 聚合。
""".

-export([start_journal/0]).
-export([validate_journal_runtime_config/0]).
-export([journal_ready/0]).

-spec start_journal() -> ok.
start_journal() ->
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok;
        {error, LoadReason} -> erlang:error({journal_load_failed, LoadReason})
    end,
    ok = validate_journal_runtime_config(),
    case application:ensure_all_started(imboy_journal) of
        {ok, _Started} -> ok;
        {error, Reason} -> erlang:error({journal_start_failed, Reason})
    end.

validate_journal_runtime_config() ->
    %% WAL-only 唯一架构（#145 清理 Legacy 残留）：storage_engine 双引擎选择词
    %% 已随 Journal main 删除，Backend 不再校验该键（配置里写它也无效果）。
    case application:get_env(imboy_journal, mode, single) of
        single -> ok;
        cluster -> validate_journal_members();
        OtherMode -> erlang:error({invalid_config, journal_mode, OtherMode})
    end,
    DataDir = application:get_env(imboy_journal, data_dir, "data/imboy_journal"),
    case filename:pathtype(DataDir) of
        absolute -> ok;
        _ -> erlang:error({invalid_config, journal_data_dir_must_be_absolute, DataDir})
    end.

%% Match the pinned Journal's three-member topology before starting the Ra app.
validate_journal_members() ->
    Members = application:get_env(imboy_journal, cluster_members, []),
    Seed = application:get_env(imboy_journal, cluster_seed_node, undefined),
    ValidNode = fun
        (N) when is_atom(N), N =/= nonode@nohost ->
            case string:split(atom_to_list(N), "@", all) of
                [Name, Host] when Name =/= [], Host =/= [] -> true;
                _ -> false
            end;
        (_) ->
            false
    end,
    case
        is_list(Members) andalso length(Members) =:= 3 andalso
            lists:all(ValidNode, Members) andalso length(lists:usort(Members)) =:= 3 andalso
            lists:member(node(), Members) andalso lists:member(Seed, Members)
    of
        true -> ok;
        false -> erlang:error({invalid_config, journal_cluster_members, Members, Seed})
    end.

journal_ready() ->
    case imboy_journal:health() of
        {ok, Members, Leader} when is_list(Members), Leader =/= undefined ->
            true;
        _ ->
            false
    end.
