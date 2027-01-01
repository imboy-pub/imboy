-module(msg_journal_route_enterprise).

%%%
% 企业域（nonce/receipt/credential）的白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append_enterprise_c2c/5,
    append_enterprise_channel/4,
    append_enterprise_group/7,
    append_enterprise_system_group/6,
    claim_external_enterprise_receipt/4,
    enterprise_group_send_context/4,
    enterprise_system_group_send_context/7,
    enterprise_system_group_member_context/2,
    mutate_enterprise_system_group_members/4,
    enterprise_system_group_member_receipt/4,
    enterprise_system_group_member_publication/3,
    settle_enterprise_system_group_member_receipt/4,
    enterprise_nonce_cutover/3,
    enterprise_receipt_cutover/3,
    publish_enterprise_resource/3,
    reserve_enterprise_nonce/4,
    settle_external_enterprise_receipt/4
]).

?MIRROR5(append_enterprise_c2c, Arg1, Arg2, Arg3, Arg4, Arg5).
?MIRROR4(append_enterprise_channel, Arg1, Arg2, Arg3, Arg4).
?MIRROR7(append_enterprise_group, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7).
?MIRROR6(append_enterprise_system_group, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6).
?MIRROR4(claim_external_enterprise_receipt, Arg1, Arg2, Arg3, Arg4).
?MIRROR4(enterprise_group_send_context, Arg1, Arg2, Arg3, Arg4).
?MIRROR7(enterprise_system_group_send_context, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7).
?MIRROR2(enterprise_system_group_member_context, Arg1, Arg2).
?MIRROR4(mutate_enterprise_system_group_members, Arg1, Arg2, Arg3, Arg4).
?MIRROR4(enterprise_system_group_member_receipt, Arg1, Arg2, Arg3, Arg4).
?MIRROR3(enterprise_system_group_member_publication, Arg1, Arg2, Arg3).
?MIRROR4(settle_enterprise_system_group_member_receipt, Arg1, Arg2, Arg3, Arg4).
?MIRROR3(enterprise_nonce_cutover, Arg1, Arg2, Arg3).
?MIRROR3(enterprise_receipt_cutover, Arg1, Arg2, Arg3).
?MIRROR3(publish_enterprise_resource, Arg1, Arg2, Arg3).
?MIRROR4(reserve_enterprise_nonce, Arg1, Arg2, Arg3, Arg4).
?MIRROR4(settle_external_enterprise_receipt, Arg1, Arg2, Arg3, Arg4).
