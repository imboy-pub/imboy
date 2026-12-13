-module(imboy_ws_action_registry).
-moduledoc "WS action 动态注册表（数据驱动路由）。".
-behaviour(gen_server).

%%%-------------------------------------------------------------------
%%% @doc
%%% WS action 动态注册表（数据驱动路由）。
%%%
%%% 与 HTTP 侧 imboy_router_registry 对齐，让 WebSocket action 可被插件扩展。
%%% 取代 message_router_logic 里 route_c2c_action / route_c2g_action 的函数头
%%% 硬编码分派——改为查表 dispatch，新增 action 无需改核心路由代码。
%%%
%%% 设计：
%%%   - ETS 表：named, protected, set, read_concurrency（高读优化）
%%%   - key = {Type, Action}，value = {Module, Function}
%%%   - 仅本 gen_server 写（protected），所有进程 O(1) 读（无 gen_server hop）
%%%   - 写操作走 gen_server:call 序列化，避免并发写竞争
%%%
%%% 启动即注册内置 action（init/1）；init_builtin/0 用于测试与重置（幂等）。
%%%
%%% @end
%%%-------------------------------------------------------------------

%% Public API
-export([
    start_link/0,
    init_builtin/0,
    register/3,
    unregister/2,
    lookup/2,
    builtin_lookup/2,
    clear/0
]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

-define(SERVER, ?MODULE).
-define(TAB, ?MODULE).

%% 内置 action → {Module, Function}（从 message_router_logic 原函数头分派迁移而来）
-define(BUILTIN_ACTIONS, [
    {<<"c2c">>, <<"message_revoke">>, msg_journal_c2c_mutation_ingress, revoke},
    {<<"c2c">>, <<"message_revoke_ack">>, msg_c2c_logic, c2c_revoke_ack},
    {<<"c2c">>, <<"message_edit">>, msg_journal_c2c_mutation_ingress, edit},
    {<<"c2c">>, <<"message_edit_ack">>, msg_c2c_logic, c2c_edit_ack},
    {<<"c2c">>, <<"message_read">>, msg_journal_c2c_mutation_ingress, read},
    {<<"c2c">>, <<"message_read_ack">>, msg_c2c_logic, c2c_read_ack},
    {<<"c2c">>, <<"message_input">>, msg_c2c_logic, c2c_input},
    {<<"c2c">>, <<"journal_c2c_lease">>, msg_c2c_logic, prepare_journal_lease},
    %% M08 / C-04 方案A：设备 ACK 事件通道（sync.device_ack.v1 → Journal
    %% devack:{uid}:{did} 分区；处理链见 msg_journal_device_ack 模块文档）。
    {<<"c2c">>, <<"device_ack">>, msg_journal_device_ack, device_ack},
    %% PG30-ACTIONS-24H T-C（freeze v1）：C2C 撤回/编辑动作经 Journal WAL 通道。
    %% 受理时点窗口判定（服务器时钟 judged_at；revoke ≤120s / edit ≤24h，
    %% 缺 target_created_at fail-closed 拒绝）→ 确定性 id
    %% act:{uid}:{peer}:{action}:{target_msg_id} → 回执 {accepted, judged_at}；
    %% 恢复后投影（msg_journal_c2c_action_revoke_edit_projection）用 PG 权威
    %% created_at 复核同一窗口并走既有 replay-safe 动作逻辑落库。
    {<<"c2c">>, <<"journal_message_revoke">>, msg_journal_c2c_mutation_ingress, revoke},
    {<<"c2c">>, <<"journal_message_edit">>, msg_journal_c2c_mutation_ingress, edit},
    %% PG30-ACTIONS-24H（freeze v1，T-B）：C2C 已读/操作确认动作通道
    %% （message.c2c.action.v1 → Journal act:{uid}:{peer} 分区，停库期间经
    %% WAL 受理回执，恢复后由 msg_journal_c2c_action_projection 投影落 PG
    %% 读模型；处理链见 msg_journal_c2c_action 模块文档）。route 名与既有
    %% 实时路径（message_read / CLIENT_ACK）并存不互斥：payload.action
    %% （read/ack）是语义权威，路由名仅是入口坐标。
    {<<"c2c">>, <<"read_action">>, msg_journal_c2c_action, c2c_action},
    {<<"c2c">>, <<"ack_action">>, msg_journal_c2c_action, c2c_action},
    {<<"c2g">>, <<"message_revoke">>, msg_journal_c2g_action, revoke_action},
    {<<"c2g">>, <<"message_revoke_ack">>, msg_c2g_logic, c2g_revoke_ack},
    {<<"c2g">>, <<"message_edit">>, msg_journal_c2g_action, edit_action},
    {<<"c2g">>, <<"message_edit_ack">>, msg_c2g_logic, c2g_edit_ack},
    %% Q04/F05（AC07/AC08）：群消息已读上报——推进 per-user per-group 已读游标
    %% （与 c2c/message_read 对称）。送达（CLIENT_ACK）与已读（本 action）自此
    %% 分离：已读游标驱动未读，client_ack 仅作 per-uid 投递确认（I1/I5）。
    {<<"c2g">>, <<"message_read">>, msg_journal_c2g_action, read_action},
    %% PG30 closeout：C2G 已读/编辑/撤回经有序 WAL 受理（c2gact:{gid} 分区）。
    %% 与 C2C 的 journal_* 入口对称：窗口按 WAL 记录的权威受理时刻判定
    %% （read 0 / revoke 120s / edit 24h），目标元数据不可信或已回收时显式拒绝。
    {<<"c2g">>, <<"journal_message_read">>, msg_journal_c2g_action, read_action},
    {<<"c2g">>, <<"journal_message_revoke">>, msg_journal_c2g_action, revoke_action},
    {<<"c2g">>, <<"journal_message_edit">>, msg_journal_c2g_action, edit_action},
    {<<"c2g">>, <<"device_ack">>, msg_journal_c2g_device_ack, device_ack},
    %% E2EE 密钥分发帧（2026-09-12 补注册）：客户端把 room key（Megolm 会话密钥，
    %% 逐设备 Olm 包裹后）作为 payload 经 C2G/C2C 通道分发，帧带顶层
    %% action = <<"e2ee_room_key">>（imboyapp group_session_service.dart:
    %% _sendRoomKeyMessage）。**未注册时 route_action/5 判 unknown_action 直接丢弃**
    %% —— 2026-09-12 活节点实证：room key 从未进入 c2g/3，群端到端加密因此拿不到
    %% 密钥（在线离线都收不到，客户端对 unknown_action 回执无处理）。
    %% 服务端对 payload 只做不透明中转：content_bearing_action/1 判 false → 跳过
    %% E2EE 门；成员校验仍走 c2g/c2c 既有的 is_member 快照。故这两个 action 属
    %% "转发面"而非"内容面"。注册它们不引入服务端可解密的密钥存储。
    {<<"c2g">>, <<"e2ee_room_key">>, msg_c2g_logic, c2g},
    {<<"c2c">>, <<"e2ee_room_key">>, msg_c2c_logic, c2c}
]).

%% ===================================================================
%% Public API
%% ===================================================================

-spec start_link() -> gen_server:start_ret().
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

%% @doc 重置为内置 action 集合（清空后重新注册）。幂等，供测试与运维重置。
-spec init_builtin() -> ok.
init_builtin() ->
    gen_server:call(?SERVER, init_builtin).

%% @doc 注册一个 WS action（插件扩展场景）。覆盖式：同 key 重复注册直接覆盖。
-spec register(binary(), binary(), {atom(), atom()}) -> ok.
register(Type, Action, {Module, Function} = MFA) when
    is_binary(Type), is_binary(Action), is_atom(Module), is_atom(Function)
->
    gen_server:call(?SERVER, {register, Type, Action, MFA}).

%% @doc 反注册一个 WS action。未注册返回 ok（幂等）。
-spec unregister(binary(), binary()) -> ok.
unregister(Type, Action) when is_binary(Type), is_binary(Action) ->
    gen_server:call(?SERVER, {unregister, Type, Action}).

%% @doc 查询 action 对应的 {Module, Function}（O(1) ETS 读，无 gen_server hop）。
%% 表未启动时（如未启动应用的单元测试）返回 undefined，调用方可回退 builtin_lookup/2。
-spec lookup(binary(), binary()) -> {ok, {atom(), atom()}} | undefined.
lookup(Type, Action) when is_binary(Type), is_binary(Action) ->
    case ets:whereis(?TAB) of
        undefined ->
            undefined;
        _ ->
            case ets:lookup(?TAB, {Type, Action}) of
                [{_, MFA}] -> {ok, MFA};
                [] -> undefined
            end
    end.

%% @doc 纯函数查内置 action（不依赖 ETS）。供 lookup 未启动时的回退，
%% 以及 message_router_logic:route_action/5 的兜底（保证单元测试不依赖应用启动）。
-spec builtin_lookup(binary(), binary()) -> {ok, {atom(), atom()}} | undefined.
builtin_lookup(Type, Action) when is_binary(Type), is_binary(Action) ->
    case lists:keyfind({Type, Action}, 1, builtin_action_list()) of
        {_, MFA} -> {ok, MFA};
        false -> undefined
    end.

%% @doc 内置 action 列表（?BUILTIN_ACTIONS 转为 {{Type,Action}, MFA} 形式）。
builtin_action_list() ->
    [{{T, A}, {M, F}} || {T, A, M, F} <- ?BUILTIN_ACTIONS].

%% @doc 清空全部注册（仅供测试与 dev）。
-spec clear() -> ok.
clear() ->
    gen_server:call(?SERVER, clear).

%% ===================================================================
%% gen_server callbacks
%% ===================================================================

init([]) ->
    %% ETS 表：named, protected, read_concurrency
    _ = ets:new(?TAB, [
        named_table,
        set,
        protected,
        {read_concurrency, true},
        {decentralized_counters, true}
    ]),
    ok = insert_builtin(),
    {ok, #{}}.

handle_call(init_builtin, _From, State) ->
    true = ets:delete_all_objects(?TAB),
    ok = insert_builtin(),
    {reply, ok, State};
handle_call({register, Type, Action, MFA}, _From, State) ->
    true = ets:insert(?TAB, {{Type, Action}, MFA}),
    {reply, ok, State};
handle_call({unregister, Type, Action}, _From, State) ->
    true = ets:delete(?TAB, {Type, Action}),
    {reply, ok, State};
handle_call(clear, _From, State) ->
    true = ets:delete_all_objects(?TAB),
    {reply, ok, State};
handle_call(_Msg, _From, State) ->
    {reply, {error, unknown_call}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Msg, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    %% ETS 表随 owner 进程消亡自动清理
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%% ===================================================================
%% Internal
%% ===================================================================

%% @doc 将内置 action 列表写入 ETS。
insert_builtin() ->
    true = ets:insert(?TAB, [{{T, A}, {M, F}} || {T, A, M, F} <- ?BUILTIN_ACTIONS]),
    ok.
