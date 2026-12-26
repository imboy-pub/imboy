-module(msg_journal_route_cs).

%%%
% 客服域（widget/response/conversation/legacy）的白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append_cs_device_ack/3,
    append_cs_widget_event/3,
    cs_conversation_replay/3,
    cs_conversation_response/3,
    cs_legacy_reservation/4,
    cs_widget_receipt/3,
    cs_widget_replay/3,
    cs_widget_response/3,
    verify_cs_device_ack/2
]).

?MIRROR3(append_cs_device_ack, Arg1, Arg2, Arg3).
?MIRROR3(append_cs_widget_event, Arg1, Arg2, Arg3).
?MIRROR3(cs_conversation_replay, Arg1, Arg2, Arg3).
?MIRROR3(cs_conversation_response, Arg1, Arg2, Arg3).
?MIRROR4(cs_legacy_reservation, Arg1, Arg2, Arg3, Arg4).
?MIRROR3(cs_widget_receipt, Arg1, Arg2, Arg3).
?MIRROR3(cs_widget_replay, Arg1, Arg2, Arg3).
?MIRROR3(cs_widget_response, Arg1, Arg2, Arg3).
?MIRROR2(verify_cs_device_ack, Arg1, Arg2).
