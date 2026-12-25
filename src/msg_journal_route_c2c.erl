-module(msg_journal_route_c2c).

%%%
% C2C 域（mutation/replay/ack 收发与投影读）的白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append_c2c_message_ack/3,
    append_c2c_mutation/4,
    c2c_mutation_accepted_at/2,
    c2c_mutation_replay_refs/4,
    c2c_projected_read_source_positions/2,
    c2c_read_source_positions/2,
    c2c_replay_refs/4
]).

?MIRROR3(append_c2c_message_ack, MsgId, Proof, Timeout).
?MIRROR4(append_c2c_mutation, Epoch, Request, Proof, Timeout).
?MIRROR2(c2c_mutation_accepted_at, EventId, Timeout).
?MIRROR4(c2c_mutation_replay_refs, Arg1, Arg2, Arg3, Arg4).
?MIRROR2(c2c_projected_read_source_positions, Event, Timeout).
?MIRROR2(c2c_read_source_positions, Arg1, Arg2).
?MIRROR4(c2c_replay_refs, Proof, After, Limit, Timeout).
