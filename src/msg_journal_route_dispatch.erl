-module(msg_journal_route_dispatch).

%%%
% Journal 调用分流：嵌入式还是独立 Journal（自 msg_journal_route 移入，
% 行为逐字保留——route 的 op 白名单面按域拆族后，分流机制集中于此）。
%
% Backend 的 Journal 读写按 mode/0 分发——local（缺省）直通本节点的
% imboy_journal facade，行为与引入分流之前逐字一致；remote 走
% msg_journal_transport_client:call_op/2 单入口（client 侧型化 op 的
% 本地守卫在 client/ops 内保持原语义）。
%
% Routes Journal calls to the embedded or the dedicated Journal.

-export([
    dispatch/2,
    mode/0
]).

%% 导出（elvis export_used_types：被导出函数 spec 引用的类型应一并导出）。
-export_type([mode/0]).

-define(MODE_KEY, {msg_journal_route, mode}).

-type mode() :: local | remote.

%% 读部署配置而不是 persistent_term：rekey 守卫在 start_journal/0 之前
%% 就要问形态，那时分流键尚未写入。
-spec mode() -> mode().
mode() ->
    persistent_term:get(?MODE_KEY, local).

dispatch(Op, Args) ->
    case mode() of
        local ->
            case msg_journal_transport_client:op_class(Op, length(Args)) of
                invalid -> {error, invalid_operation};
                _ -> apply(imboy_journal, Op, Args)
            end;
        remote ->
            msg_journal_transport_client:call_op(Op, Args)
    end.
