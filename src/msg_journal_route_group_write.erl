-module(msg_journal_route_group_write).

%%%
% 群组写路径域的白名单镜像族（send/mute/alias/role/parent 写操作）。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    activate_group_baseline/6,
    supports_personal_group_activation/1,
    supports_workspace_group_activation/1,
    bind_group_moderation_roles/5,
    bind_parent_group_moderation_roles/5,
    activate_parent_group_baseline/7,
    admit_channel_group_member/8,
    append_authorized_group_mute/4,
    append_group_action/5,
    append_group_alias/6,
    append_group_device_ack/5,
    append_group_mute/5,
    append_group_role_change/4,
    append_group_with_sequence/6,
    dissolve_group/5,
    enable_group_encryption/5,
    hold_group_parent_authority/6,
    leave_group/5,
    remove_group_member/5,
    publish_group_parent_authority/7,
    rejoin_group/9,
    revoke_group_parent_member/8,
    set_group_member/6
]).

?MIRROR6(activate_group_baseline, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6).
?MIRROR1(supports_personal_group_activation, Timeout).
?MIRROR1(supports_workspace_group_activation, Timeout).
?MIRROR5(bind_group_moderation_roles, Tenant, Group, Epoch, Roles, Timeout).
?MIRROR5(bind_parent_group_moderation_roles, Tenant, Group, Epoch, Roles, Timeout).
?MIRROR7(activate_parent_group_baseline, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7).
?MIRROR8(admit_channel_group_member, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8).
?MIRROR4(append_authorized_group_mute, Arg1, Arg2, Arg3, Arg4).
?MIRROR5(append_group_action, Group, Epoch, Request, Proof, Timeout).
?MIRROR6(append_group_alias, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6).
?MIRROR5(append_group_device_ack, Group, Epoch, Target, Proof, Timeout).
?MIRROR5(append_group_mute, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR4(append_group_role_change, Arg1, Arg2, Arg3, Arg4).
?MIRROR6(append_group_with_sequence, Event, Group, Epoch, MV, Proof, Timeout).
?MIRROR5(dissolve_group, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR5(enable_group_encryption, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR6(hold_group_parent_authority, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6).
?MIRROR5(leave_group, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR5(remove_group_member, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR7(publish_group_parent_authority, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7).
?MIRROR9(rejoin_group, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8, Arg9).
?MIRROR8(revoke_group_parent_member, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8).
?MIRROR6(set_group_member, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6).
