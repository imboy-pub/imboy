-module(imboy_journal_boot).
-moduledoc """
Journal 装配与健康（IMBOY-PG30 拆分，2026-12-16，自 imboy_app 迁出）。

start_journal/0 在 rekey 守卫与迁移之后拉起 Journal 应用（OTP 28+
原生 json / Ra 拓扑校验在应用启动内完成）；validate_journal_runtime_config/0
是 sys.config 的 mode/data_dir/三成员拓扑 fail-fast 校验，发布脚本
（scripts/release/validate_boot_config.escript）按同判口径独立实现；
journal_ready/0 供 imboy_app:readiness/0 聚合。

部署形态由 `imboy` 应用的 `journal_transport` 选择（缺省 `local`）：

  * `local` —— 嵌入式：本节点打开 Journal 数据目录并启动 Ra（上述路径）。
  * `remote` —— 独立 Journal：本节点不打开任何 Journal 数据目录、不启动
    嵌入式应用；只加载它以提供纯函数（fence / encode 等），并校验 mTLS
    端点配置（缺键即拒启）。连接进程由 imboy_sup 经 start_transport_client/0
    拉起，白名单内的 Journal 读写经 msg_journal_route 分流。
""".

-export([start_journal/0]).
-export([validate_journal_runtime_config/0]).
-export([journal_ready/0]).
-export([mode/0]).
-export([validate_transport_config/0]).
-export([start_transport_client/0]).

-define(ROUTE_MODE_KEY, {msg_journal_route, mode}).

%% 导出（elvis export_used_types：被导出函数 spec 引用的类型应一并导出）。
-export_type([mode/0]).
-type mode() :: local | remote.

%% 读部署配置而不是 persistent_term：rekey 守卫在 start_journal/0 之前
%% 就要问形态，那时分流键尚未写入。
-spec mode() -> mode().
mode() ->
    case application:get_env(imboy, journal_transport, local) of
        remote -> remote;
        _ -> local
    end.

-spec start_journal() -> ok.
start_journal() ->
    Mode = mode(),
    ok = persistent_term:put(?ROUTE_MODE_KEY, Mode),
    case Mode of
        local -> start_embedded();
        remote -> start_remote()
    end.

start_embedded() ->
    ensure_journal_app_loaded(),
    ok = validate_journal_runtime_config(),
    case application:ensure_all_started(imboy_journal) of
        {ok, _Started} -> ok;
        {error, Reason} -> erlang:error({journal_start_failed, Reason})
    end.

%% 两形态共用的应用装载：已装载视为成功，其余装载失败按
%% journal_load_failed 崩溃（原两处重复块抽取，行为逐字保留）。
ensure_journal_app_loaded() ->
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok;
        {error, LoadReason} -> erlang:error({journal_load_failed, LoadReason})
    end.

%% 独立 Journal：本节点只借用 imboy_journal 的纯函数，不启动它。
start_remote() ->
    ensure_journal_app_loaded(),
    %% 走到这里端点配置已由 validate_transport_config/0 在迁移前校验过；
    %% 保留一次是为了让直接调用 start_journal/0 的路径同样 fail-fast。
    _ = msg_journal_transport_client:load_config(),
    {ok, _} = application:ensure_all_started(ssl),
    ok.

%% 独立 Journal 的端点配置校验：缺键 / 类型不符即 erlang:error（fail-fast）。
%% remote 是显式部署选择，配置不全没有安全的降级去处；且必须早于数据库迁移
%% ——与 rekey 守卫同口径：拒绝启动的节点不先改动 schema。嵌入式形态没有
%% 端点，直接通过。
-spec validate_transport_config() -> ok.
validate_transport_config() ->
    case mode() of
        local ->
            ok;
        remote ->
            _ = msg_journal_transport_client:load_config(),
            ok
    end.

%% imboy_sup 的 child 入口：嵌入式形态下不占 supervision tree 的位置。
-spec start_transport_client() -> {ok, pid()} | ignore | {error, term()}.
start_transport_client() ->
    case msg_journal_route_dispatch:mode() of
        remote -> msg_journal_transport_client:start_link();
        local -> ignore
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

%% 独立 Journal 由远端返回健康状态。嵌入式集群还须证明多数派可用。
%% 就绪探针不替代业务写入时的租约和权限校验。
-spec journal_ready() -> boolean().
journal_ready() ->
    case msg_journal_route_ops:health() of
        {ok, Members, Leader} when is_list(Members), Leader =/= undefined ->
            case {msg_journal_route_dispatch:mode(), application:get_env(imboy_journal, mode)} of
                {local, {ok, cluster}} ->
                    lists:member(Leader, Members) andalso quorum_ready(Leader);
                _ ->
                    true
            end;
        _ ->
            false
    end.

%% ra:members/1 能从失联的旧 leader 读出成员表。用只读一致性查询确认
%% 当前任期仍有多数派响应，只返回 WAL 状态是否已初始化。
quorum_ready(Leader) ->
    try ra:consistent_query(Leader, {maps, is_key, [name]}, 1000) of
        {ok, true, Leader} -> true;
        _ -> false
    catch
        exit:_ -> false
    end.
