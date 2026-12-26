-module(msg_journal_route).

%%%
% Journal 调用分流入口（型化 op 保留在本模块）：本模块只保留 local/remote
% 形态不对称、不能走通用 dispatch 的 op；纯委托 op 已按域拆族到
% msg_journal_route_* 各族模块，分流机制在 msg_journal_route_dispatch。
%
% Typed ops whose local/remote shapes differ stay here; pure delegates
% moved to the msg_journal_route_* family modules.

-export([
    append_c2c_action/4,
    append_device_ack/4
]).

append_c2c_action(Proof, Event, PayloadMap, Timeout) ->
    case msg_journal_route_dispatch:mode() of
        local -> imboy_journal:append_if_session_lease(Proof, Event, Timeout);
        remote -> msg_journal_transport_ops:append_c2c_action(Proof, Event, PayloadMap, Timeout)
    end.
%% C2C 撤回/编辑/已读耐久通道（c2cmut:）：facade 同名同 arity，local 直通、
%% remote 走 wire。写、回执 accepted_at、投影 verify 与源位置读四件套齐全。
%% C2C durable revoke/edit/read channel (c2cmut:): same facade names and
%% arities, so local dispatches straight through and remote goes over the
%% wire. Write, receipt accepted_at, projection verify and source-position
%% lookups are all covered.

append_device_ack(Proof, Event, PayloadMap, Timeout) ->
    case msg_journal_route_dispatch:mode() of
        local -> imboy_journal:append_if_session_lease(Proof, Event, Timeout);
        remote -> msg_journal_transport_ops:append_device_ack(Proof, Event, PayloadMap, Timeout)
    end.
%% S2C 收件人通知（系统侧写入）：facade 同名同 arity，local 直通、remote 走
%% wire（授权=backend 证书角色 + 服务端事件派生）。
%% S2C recipient notice (system-side write): same facade name and arity, so
%% local dispatches straight through and remote goes on the wire
%% (authorization = backend cert role + server-side event derivation).
