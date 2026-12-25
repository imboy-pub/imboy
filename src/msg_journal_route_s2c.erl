-module(msg_journal_route_s2c).

%%%
% S2C 域（delete/notice/replay）的白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append_s2c_delete/6,
    append_s2c_device_ack/3,
    s2c_group_recipient_status/6,
    s2c_replay_refs/4,
    verify_s2c_delete/2,
    verify_s2c_device_ack/2
]).

?MIRROR6(append_s2c_delete, Action, Scope, Target, Epoch, Proof, Timeout).
?MIRROR3(append_s2c_device_ack, Target, Proof, Timeout).
?MIRROR6(s2c_group_recipient_status, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6).
?MIRROR4(s2c_replay_refs, Arg1, Arg2, Arg3, Arg4).
?MIRROR2(verify_s2c_delete, Event, Timeout).
?MIRROR2(verify_s2c_device_ack, Event, Timeout).
