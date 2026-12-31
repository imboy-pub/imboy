-module(msg_journal_route_group_read).

%%%
% 群组读路径域的白名单镜像族（replay/status/notice/context 查询）。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    check_group_action_replay/5,
    check_group_alias_notice/8,
    check_group_mute_notice/8,
    check_group_parent_authority/5,
    check_group_replay_tenure/5,
    check_group_role_notice/5,
    check_s2c_group_recipient/5,
    group_action_recipients/4,
    group_action_replay_ranges/2,
    group_alias_member_context/3,
    group_member_status/5,
    group_member_status_batch/4,
    group_parent_departure_ready/5,
    group_parent_departure_snapshot/7,
    group_rejoin_context/5,
    group_replay_ranges/2,
    group_role_receipt/4,
    group_send_context/4,
    parent_group_moderation_roles_ready/5,
    personal_group_scope_ready/4,
    record_personal_group_scope/4,
    supports_read_only_group_parent/1,
    c2g_attachment_write_ready/1,
    c2g_attachment_reader_identity/1
]).

?MIRROR5(check_group_action_replay, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR8(check_group_alias_notice, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8).
?MIRROR8(check_group_mute_notice, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8).
?MIRROR5(check_group_parent_authority, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR5(check_group_replay_tenure, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR5(check_group_role_notice, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR5(check_s2c_group_recipient, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR4(group_action_recipients, Group, Epoch, Proof, Timeout).
?MIRROR2(group_action_replay_ranges, Arg1, Arg2).
?MIRROR3(group_alias_member_context, Arg1, Arg2, Arg3).
?MIRROR5(group_member_status, Group, Tenant, Epoch, Actor, Timeout).
?MIRROR4(group_member_status_batch, Tenant, Actor, Groups, Timeout).
?MIRROR5(group_parent_departure_ready, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR7(group_parent_departure_snapshot, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7).
?MIRROR5(group_rejoin_context, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR2(group_replay_ranges, Arg1, Arg2).
?MIRROR4(group_role_receipt, Arg1, Arg2, Arg3, Arg4).
?MIRROR4(group_send_context, Group, Epoch, Proof, Timeout).
?MIRROR5(parent_group_moderation_roles_ready, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR4(personal_group_scope_ready, Arg1, Arg2, Arg3, Arg4).
?MIRROR4(record_personal_group_scope, Arg1, Arg2, Arg3, Arg4).
?MIRROR1(supports_read_only_group_parent, Arg1).
?MIRROR1(c2g_attachment_write_ready, Timeout).
?MIRROR1(c2g_attachment_reader_identity, Timeout).
