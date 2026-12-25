-module(msg_journal_route_rtc).

%%%
% RTC 域（signal/delivery/lease）的白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append_rtc_signal/4,
    check_rtc_delivery_leases/4,
    check_rtc_sender_at_head/3,
    check_rtc_sibling_leases/4,
    read_rtc_call/3
]).

?MIRROR4(append_rtc_signal, Arg1, Arg2, Arg3, Arg4).
?MIRROR4(check_rtc_delivery_leases, Arg1, Arg2, Arg3, Arg4).
?MIRROR3(check_rtc_sender_at_head, Arg1, Arg2, Arg3).
?MIRROR4(check_rtc_sibling_leases, Arg1, Arg2, Arg3, Arg4).
?MIRROR3(read_rtc_call, Arg1, Arg2, Arg3).
