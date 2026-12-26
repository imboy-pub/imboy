-module(msg_journal_route_recipient).

%%%
% 收件人提示/回执域的白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append_recipient/5,
    append_recipient_at/6,
    complete_recipient_hint/3,
    due_recipient_hints/2,
    scheduled_recipient_holds/4,
    scheduled_recipient_mutation/6,
    verify_recipient/2
]).

?MIRROR5(append_recipient, Tenant, Recipient, Source, Payload, Timeout).
?MIRROR6(append_recipient_at, Tenant, Recipient, Source, Payload, Due, Timeout).
?MIRROR3(complete_recipient_hint, Due, Id, Timeout).
?MIRROR2(due_recipient_hints, Limit, Timeout).
?MIRROR4(scheduled_recipient_holds, Tenant, After, Limit, Timeout).
?MIRROR6(scheduled_recipient_mutation, Tenant, Recipient, Source, Action, Token, Timeout).
?MIRROR2(verify_recipient, Event, Timeout).
