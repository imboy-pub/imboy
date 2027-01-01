-module(msg_journal_transport_codec).
-moduledoc """
独立 Journal 窄传输的线编解码（纯函数，无状态）。

请求侧把 `imboy_journal` facade 的参数重建为 Journal 侧
`imboy_journal_transport:decode_op/3` 接受的显式 JSON 键；回复侧把 transport
的 `jsonable` 结果还原成 facade 的原生返回形状（`{ok, Reply, ServerId}` /
`{timeout, ServerId}` / `{error, Reason}`），使调用方的模式匹配与嵌入式模式
逐字一致。还原只做结构化重建：map 键按 journal 数据键白名单还原（白名单外
的键保持 binary，契约漂移显式暴露而不是静默等值；不依赖本节点的模块加载
时序），错误码用受限 `binary_to_atom/2`（长度与字符集受限；只有经 mTLS 认证
的对端才会到达这里）。

Wire codec for the dedicated-Journal narrow transport (pure, stateless).

The request side rebuilds `imboy_journal` facade arguments into the explicit
JSON keys accepted by `imboy_journal_transport:decode_op/3` on the Journal
side. The reply side restores the transport's `jsonable` output into the
facade's native return shapes (`{ok, Reply, ServerId}` / `{timeout, ServerId}`
/ `{error, Reason}`) so caller pattern matches stay identical with the
embedded mode. Restoration is structural only: map keys are restored through
the Journal data-key allowlist (keys outside it stay binary, so a contract
drift surfaces instead of comparing equal by accident) and error
codes through a bounded `binary_to_atom/2` (length and charset bounded; only
an mTLS-authenticated peer can reach this path).
""".

-export([request/3]).
-export([reply/2]).
-export([decode/2]).
-export([wire_args/2]).

-define(PROTOCOL_VERSION, 1).
%% 与 Journal 侧 deadline_max_ms 缺省一致；客户端等待另加余量。
-define(WIRE_DEADLINE_MAX_MS, 5000).
-define(MAX_ERROR_CODE_BYTES, 64).
-define(MAX_NODE_NAME_BYTES, 253).

%% journal 侧 transport 的 jsonable 把元组降为 list、原子降为 binary；
%% 这些标签只在元组首位出现，是还原元组的唯一依据。
-define(TUPLE_TAGS, [<<"ok">>, <<"error">>, <<"timeout">>, <<"journal_unavailable">>]).
%% {ok, Tag, ...} 第二位的状态词（有限集合，不创建新原子）。
-define(STATE_TAGS, [
    <<"ok">>,
    <<"unowned">>,
    <<"committed">>,
    <<"duplicate">>,
    <<"checkpointed">>,
    <<"active">>,
    <<"revoked">>
]).
%% ra:leader_query 的 Reply 带 {{Index, Term}, Value} 包装。
-define(LEADER_QUERY_OPS, [overview, list_partitions, partition_head, checkpoint_position]).

%% ===================================================================
%% 请求 / Request
%% ===================================================================

-spec request(binary(), atom(), [term()]) -> binary().
request(ReqId, Op, Args) ->
    %% json:encode/1 返回 iolist；ssl:send 之前压成单帧 binary。
    Line = iolist_to_binary(
        json:encode(#{
            <<"v">> => ?PROTOCOL_VERSION,
            <<"req">> => ReqId,
            <<"op">> => op_name(Op),
            <<"args">> => wire_args(Op, Args)
        })
    ),
    <<Line/binary, "\n">>.

%% wire op 名与 facade 函数同名，唯一例外：Journal 侧白名单把
%% append_if_owner_and_lease 命名为 append_owned_c2c。
op_name(append_if_owner_and_lease) ->
    <<"append_owned_c2c">>;
op_name(append_if_owner_and_revisions) ->
    <<"append_owned_c2c_with_revisions">>;
op_name(Op) ->
    atom_to_binary(Op, utf8).

%% facade 参数 → wire args（与 Journal 侧 decode_op/3 的键逐一对应）。
-spec wire_args(atom(), [term()]) -> map().
wire_args(health, []) ->
    #{};
wire_args(overview, []) ->
    #{};
wire_args(list_partitions, []) ->
    #{};
wire_args(check_c2c_lease, [Proof, Timeout]) ->
    #{<<"proof">> => proof(c2c_send, Proof), <<"timeout_ms">> => timeout(Timeout)};
wire_args(check_session_lease, [Proof, Timeout]) ->
    #{<<"proof">> => proof(session, Proof), <<"timeout_ms">> => timeout(Timeout)};
wire_args(Op, [Aud, Identity, Timeout]) when
    Op =:= current_lease_versions;
    Op =:= ensure_lease_versions;
    Op =:= ensure_enterprise_lease_versions_at
->
    #{
        <<"aud">> => aud(Aud),
        <<"identity">> => identity(Aud, Identity),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(activate_partition_cutover, [Key, Tenant, Epoch, JStart, CStart, High, Timeout]) ->
    #{
        <<"partition_key">> => Key,
        <<"tenant">> => Tenant,
        <<"epoch">> => Epoch,
        <<"journal_start_seq">> => JStart,
        <<"conv_start_seq">> => CStart,
        <<"legacy_high_water_seq">> => High,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [Key, Timeout]) when Op =:= partition_cutover; Op =:= partition_head ->
    #{<<"partition_key">> => Key, <<"timeout_ms">> => timeout(Timeout)};
wire_args(projection_witness, [Data, _]) ->
    Data;
wire_args(Op, [Data, _]) when
    Op =:= projection_binding; Op =:= projection_progress; Op =:= projection_submit
->
    msg_journal_projection_remote:args(Data);
wire_args(read_partition_page, [Key, From, Limit, Timeout]) ->
    #{
        <<"partition_key">> => Key,
        <<"from_seq">> => From,
        <<"limit">> => Limit,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(checkpoint_position, [Consumer, Key]) ->
    #{<<"consumer">> => Consumer, <<"partition_key">> => Key};
wire_args(checkpoint, [Consumer, Key, Through, Timeout]) ->
    #{
        <<"consumer">> => Consumer,
        <<"partition_key">> => Key,
        <<"through_seq">> => Through,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_if_owner_and_revisions, [
    #{revision_preconditions_required := true} = Event, Epoch, Proof, Expected, Timeout
]) ->
    #{
        <<"event">> => (event(Event))#{<<"revision_preconditions_required">> => true},
        <<"epoch">> => Epoch,
        <<"proof">> => proof(c2c_send, Proof),
        <<"expected_revisions_b64">> => etf_b64(Expected),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_if_owner_and_lease, [Event, _, _, _]) when
    is_map_key(revision_preconditions_required, Event);
    is_map_key(revision_precondition_digest, Event)
->
    error(revision_precondition_required);
wire_args(append_if_owner_and_lease, [Event, Epoch, Proof, Timeout]) ->
    #{
        <<"event">> => event(Event),
        <<"epoch">> => Epoch,
        <<"proof">> => proof(c2c_send, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(c2c_replay_refs, [Proof, After, Limit, Timeout]) ->
    #{
        <<"proof">> => proof(session, Proof),
        <<"after">> => After,
        <<"limit">> => Limit,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(confirmed_c2c_devices, [Target, Tenant, To, Devices, Timeout]) ->
    #{
        <<"target">> => Target,
        <<"tenant">> => Tenant,
        <<"to">> => To,
        <<"devices">> => Devices,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_c2c_message_ack, [Target, Proof, Timeout]) ->
    #{
        <<"target_id">> => Target,
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
%% 设备 ACK：wire 只带 proof + payload 标量 map（键已全为 binary，天然
%% jsonable）。Event 在 remote 侧不逐字段发送——Journal 端从 proof 身份
%% 重建同一事件，这里只保留参数位以满足统一 call 形状。
%% Device ACK: the wire carries proof + the payload scalar map (all keys are
%% binaries, natively jsonable). Event is not serialized field by field — the
%% Journal rebuilds the same event from the proof identity; the parameter slot
%% exists to keep the uniform call shape.
wire_args(append_device_ack, [Proof, _Event, PayloadMap, Timeout]) ->
    #{
        <<"proof">> => proof(session, Proof),
        <<"payload">> => PayloadMap,
        <<"timeout_ms">> => timeout(Timeout)
    };
%% 收件人通知：wire 带 tenant/recipient/source/payload（正文 opaque binary
%% 原样上行，Journal 端派生事件）。
%% Recipient notice: the wire carries tenant/recipient/source/payload (the
%% opaque body goes up as-is; the Journal derives the event).
wire_args(append_recipient, [Tenant, Recipient, Source, Payload, Timeout]) ->
    #{
        <<"tenant">> => Tenant,
        <<"recipient">> => Recipient,
        <<"source">> => Source,
        <<"payload">> => Payload,
        <<"timeout_ms">> => timeout(Timeout)
    };
%% verify_recipient 的事件不能用 event/1——它按 reserved 字段丢弃
%% partition_seq，而机器哈希恰含该键之外的全部字段。
%% verify_recipient's event cannot go through event/1 — that drops
%% partition_seq as a reserved field, while the machine hash covers exactly
%% every other field of the read-back event.
wire_args(verify_recipient, [Event, Timeout]) ->
    #{
        <<"event">> => verify_recipient_event(Event),
        <<"timeout_ms">> => timeout(Timeout)
    };
%% C2C read/ack 动作：wire 只带 proof + payload 标量 map（全 binary 键，天然
%% jsonable）；Event 不逐字段发送，Journal 端按 proof 身份重建同一事件。
%% C2C read/ack action: the wire carries only proof + the payload scalar map
%% (all binary keys, natively jsonable); Event is not serialized field by
%% field — the Journal rebuilds it from the proof identity.
wire_args(append_c2c_action, [Proof, _Event, PayloadMap, Timeout]) ->
    #{
        <<"proof">> => proof(session, Proof),
        <<"payload">> => PayloadMap,
        <<"timeout_ms">> => timeout(Timeout)
    };
%% c2c_mutation：proof-carrying 型化 op，wire 带 c2c_send proof + epoch +
%% request 标量（kind 原子转 binary）；事件由机器端按 proof 派生。
%% c2c_mutation: proof-carrying typed op; the wire carries c2c_send proof +
%% epoch + request scalars (kind atom to binary); the machine derives the event.
wire_args(append_c2c_mutation, [Epoch, Request, Proof, Timeout]) ->
    #{
        <<"epoch">> => Epoch,
        <<"request">> => mutation_request(Request),
        <<"proof">> => proof(c2c_send, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(c2c_mutation_accepted_at, [EventId, Timeout]) ->
    #{<<"event_id">> => EventId, <<"timeout_ms">> => timeout(Timeout)};
%% verify/源位置查询的事件序列化：带 partition_seq 与 accepted_at_ms（机器哈希
%% 去掉这两键），并保留可选 request_time_ms；不能用 event/1（会丢 partition_seq、
%% 也没有 accepted_at_ms）。
%% Event serialization for verify / source-position queries: includes
%% partition_seq and accepted_at_ms (which the machine digest excludes) and
%% keeps optional request_time_ms; event/1 cannot be reused (it drops
%% partition_seq and has no accepted_at_ms).
wire_args(Op, [Event, Timeout]) when
    Op =:= verify_c2c_mutation; Op =:= c2c_projected_read_source_positions
->
    #{
        <<"event">> => mutation_verify_event(Event),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(get_event, [EventId, Timeout]) ->
    #{<<"event_id">> => EventId, <<"timeout_ms">> => timeout(Timeout)};
wire_args(due_recipient_hints, [Limit, Timeout]) ->
    #{<<"limit">> => Limit, <<"timeout_ms">> => timeout(Timeout)};
wire_args(complete_recipient_hint, [Due, Id, Timeout]) ->
    #{<<"due">> => Due, <<"id">> => Id, <<"timeout_ms">> => timeout(Timeout)};
wire_args(append_recipient_at, [Tenant, Recipient, Source, Payload, Due, Timeout]) ->
    #{
        <<"tenant">> => Tenant,
        <<"recipient">> => Recipient,
        <<"source">> => Source,
        <<"payload">> => Payload,
        <<"due">> => Due,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(scheduled_recipient_mutation, [Tenant, Recipient, Source, Action, Token, Timeout]) ->
    #{
        <<"tenant">> => Tenant,
        <<"recipient">> => Recipient,
        <<"source">> => Source,
        <<"action">> => reminder_action(Action),
        <<"token">> => Token,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(scheduled_recipient_holds, [Tenant, After, Limit, Timeout]) ->
    #{
        <<"tenant">> => Tenant,
        <<"after">> => After,
        <<"limit">> => Limit,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(group_member_status, [Group, Tenant, Epoch, Actor, Timeout]) ->
    #{
        <<"group">> => Group,
        <<"tenant">> => Tenant,
        <<"epoch">> => Epoch,
        <<"actor">> => Actor,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_group_action, [Group, Epoch, Request, Proof, Timeout]) ->
    #{
        <<"group">> => Group,
        <<"epoch">> => Epoch,
        <<"request">> => group_action_request(Request),
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(group_action_recipients, [Group, Epoch, Proof, Timeout]) ->
    #{
        <<"group">> => Group,
        <<"epoch">> => Epoch,
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(set_lease_fence, [Key, Version, Status, Timeout]) ->
    #{
        <<"key">> => lease_key_wire(Key),
        <<"version">> => Version,
        <<"status">> => lease_status_wire(Status),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(partition_owner, [Partition, Timeout]) ->
    #{
        <<"partition_key">> =>
            case is_binary(Partition) of
                true -> Partition;
                false -> <<>>
            end,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(expiring_grant, [Tenant, Operation, Timeout]) ->
    #{
        <<"tenant">> =>
            case is_binary(Tenant) of
                true -> Tenant;
                false -> <<>>
            end,
        <<"operation">> => grant_operation_wire(Operation),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(group_send_context, [Group, Epoch, Proof, Timeout]) ->
    #{
        <<"group">> => Group,
        <<"epoch">> => Epoch,
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_group_with_sequence, [Event, Group, Epoch, MemberVersion, Proof, Timeout]) ->
    #{
        <<"group">> => Group,
        <<"epoch">> => Epoch,
        <<"member_version">> => MemberVersion,
        <<"event_b64">> => etf_b64(Event),
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(group_member_status_batch, [Tenant, Actor, Groups, Timeout]) ->
    #{
        <<"tenant">> =>
            case is_binary(Tenant) of
                true -> Tenant;
                false -> <<>>
            end,
        <<"actor">> => Actor,
        <<"groups">> => group_pairs_wire(Groups),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_group_device_ack, [Group, Epoch, Target, Proof, Timeout]) ->
    #{
        <<"group">> => Group,
        <<"epoch">> => Epoch,
        <<"target_b64">> => etf_b64(Target),
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_s2c_device_ack, [Target, Proof, Timeout]) ->
    #{
        <<"target">> =>
            case is_binary(Target) of
                true -> Target;
                false -> <<>>
            end,
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [Event, Timeout]) when
    Op =:= verify_s2c_device_ack;
    Op =:= verify_s2c_delete
->
    #{
        <<"event_b64">> => etf_b64(Event),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(append_s2c_delete, [Action, Scope, Target, Epoch, Proof, Timeout]) ->
    Aud =
        case Action of
            <<"C2C_DEL_EVERYONE">> -> c2c_send;
            _ -> session
        end,
    #{
        <<"action">> =>
            case is_binary(Action) of
                true -> Action;
                false -> <<>>
            end,
        <<"scope">> => Scope,
        <<"target">> =>
            case is_binary(Target) of
                true -> Target;
                false -> <<>>
            end,
        <<"epoch">> => Epoch,
        <<"proof">> => proof(Aud, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [Request, Proof, Timeout]) when
    Op =:= append_fenced_event;
    Op =:= fenced_event_receipt
->
    #{
        <<"request_b64">> => etf_b64(Request),
        <<"proof">> => proof(session, Proof),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(verify_fenced_event, [Event, Timeout]) ->
    #{
        <<"event_b64">> => etf_b64(Event),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(channel_audience, [Tenant, Operation, Timeout]) ->
    #{
        <<"tenant">> =>
            case is_binary(Tenant) of
                true -> Tenant;
                false -> <<>>
            end,
        <<"operation_b64">> => etf_b64(Operation),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [Tenant, Group, Epoch, Roles, Timeout]) when
    (Op =:= bind_group_moderation_roles orelse Op =:= bind_parent_group_moderation_roles),
    is_binary(Tenant),
    is_integer(Group),
    is_integer(Epoch),
    is_map(Roles),
    map_size(Roles) =< 5000
->
    %% Reconstruct the bounded JSON roster without silently dropping malformed entries.
    Entries = maps:to_list(Roles),
    WireRoles =
        case
            lists:all(
                fun
                    ({Uid, {Version, Rank}}) ->
                        is_integer(Uid) andalso is_integer(Version) andalso is_integer(Rank);
                    (_) ->
                        false
                end,
                Entries
            )
        of
            true -> [[Uid, Version, Rank] || {Uid, {Version, Rank}} <- lists:sort(Entries)];
            false -> []
        end,
    #{
        <<"tenant">> => Tenant,
        <<"group">> => Group,
        <<"epoch">> => Epoch,
        <<"roles">> => WireRoles,
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [_Tenant, _Group, _Epoch, _Roles, Timeout]) when
    Op =:= bind_group_moderation_roles; Op =:= bind_parent_group_moderation_roles
->
    #{<<"timeout_ms">> => timeout(Timeout)};
wire_args(Op, [Timeout]) when
    Op =:= supports_personal_group_activation;
    Op =:= supports_workspace_group_activation;
    Op =:= c2g_attachment_write_ready;
    Op =:= c2g_attachment_reader_identity;
    Op =:= supports_channel_admission;
    Op =:= supports_read_only_group_parent
->
    #{
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, Timeout]) when
    Op =:= enterprise_system_group_member_context;
    Op =:= append;
    Op =:= c2c_read_source_positions;
    Op =:= group_action_replay_ranges;
    Op =:= group_replay_ranges;
    Op =:= verify_cs_device_ack
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, Timeout]) when
    Op =:= append_cs_device_ack;
    Op =:= append_cs_widget_event;
    Op =:= check_rtc_sender_at_head;
    Op =:= cs_conversation_replay;
    Op =:= cs_conversation_response;
    Op =:= cs_widget_receipt;
    Op =:= cs_widget_replay;
    Op =:= cs_widget_response;
    Op =:= enterprise_nonce_cutover;
    Op =:= enterprise_receipt_cutover;
    Op =:= group_alias_member_context;
    Op =:= publish_enterprise_resource;
    Op =:= read_rtc_call;
    Op =:= revision_fence
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, A3, Timeout]) when
    Op =:= mutate_enterprise_system_group_members;
    Op =:= enterprise_system_group_member_receipt;
    Op =:= enterprise_system_group_member_publication;
    Op =:= settle_enterprise_system_group_member_receipt;
    Op =:= append_authorized_group_mute;
    Op =:= append_enterprise_channel;
    Op =:= append_group_role_change;
    Op =:= append_rtc_signal;
    Op =:= c2c_mutation_replay_refs;
    Op =:= check_rtc_delivery_leases;
    Op =:= check_rtc_sibling_leases;
    Op =:= claim_external_enterprise_receipt;
    Op =:= cs_legacy_reservation;
    Op =:= enterprise_group_send_context;
    Op =:= group_role_receipt;
    Op =:= personal_group_scope_ready;
    Op =:= record_personal_group_scope;
    Op =:= reserve_enterprise_nonce;
    Op =:= s2c_replay_refs;
    Op =:= settle_external_enterprise_receipt
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"arg3_b64">> => etf_b64(A3),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, A3, A4, Timeout]) when
    Op =:= append_enterprise_c2c;
    Op =:= append_group_mute;
    Op =:= check_group_action_replay;
    Op =:= check_group_parent_authority;
    Op =:= check_group_replay_tenure;
    Op =:= check_group_role_notice;
    Op =:= check_s2c_group_recipient;
    Op =:= dissolve_group;
    Op =:= enable_group_encryption;
    Op =:= group_parent_departure_ready;
    Op =:= group_rejoin_context;
    Op =:= leave_group;
    Op =:= remove_group_member;
    Op =:= parent_group_moderation_roles_ready
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"arg3_b64">> => etf_b64(A3),
        <<"arg4_b64">> => etf_b64(A4),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, A3, A4, A5, Timeout]) when
    Op =:= append_enterprise_system_group;
    Op =:= activate_group_baseline;
    Op =:= append_group_alias;
    Op =:= hold_group_parent_authority;
    Op =:= s2c_group_recipient_status;
    Op =:= set_group_member
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"arg3_b64">> => etf_b64(A3),
        <<"arg4_b64">> => etf_b64(A4),
        <<"arg5_b64">> => etf_b64(A5),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, A3, A4, A5, A6, Timeout]) when
    Op =:= activate_parent_group_baseline;
    Op =:= append_enterprise_group;
    Op =:= enterprise_system_group_send_context;
    Op =:= group_parent_departure_snapshot;
    Op =:= publish_group_parent_authority
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"arg3_b64">> => etf_b64(A3),
        <<"arg4_b64">> => etf_b64(A4),
        <<"arg5_b64">> => etf_b64(A5),
        <<"arg6_b64">> => etf_b64(A6),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, A3, A4, A5, A6, A7, Timeout]) when
    Op =:= admit_channel_group_member;
    Op =:= check_group_alias_notice;
    Op =:= check_group_mute_notice;
    Op =:= peer_leave_status;
    Op =:= revoke_group_parent_member
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"arg3_b64">> => etf_b64(A3),
        <<"arg4_b64">> => etf_b64(A4),
        <<"arg5_b64">> => etf_b64(A5),
        <<"arg6_b64">> => etf_b64(A6),
        <<"arg7_b64">> => etf_b64(A7),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(Op, [A1, A2, A3, A4, A5, A6, A7, A8, Timeout]) when
    Op =:= rejoin_group
->
    #{
        <<"arg1_b64">> => etf_b64(A1),
        <<"arg2_b64">> => etf_b64(A2),
        <<"arg3_b64">> => etf_b64(A3),
        <<"arg4_b64">> => etf_b64(A4),
        <<"arg5_b64">> => etf_b64(A5),
        <<"arg6_b64">> => etf_b64(A6),
        <<"arg7_b64">> => etf_b64(A7),
        <<"arg8_b64">> => etf_b64(A8),
        <<"timeout_ms">> => timeout(Timeout)
    };
wire_args(fenced_partition_progress, [Consumer, Partition, Timeout]) ->
    #{
        <<"consumer">> =>
            case is_binary(Consumer) of
                true -> Consumer;
                false -> <<>>
            end,
        <<"partition_key">> =>
            case is_binary(Partition) of
                true -> Partition;
                false -> <<>>
            end,
        <<"timeout_ms">> => timeout(Timeout)
    }.

%% Event/Target 含非 UTF-8 payload、精确键与内层值，经确定性 ETF 上 wire，
%% Journal 侧用 binary_to_term(..., [safe]) 还原，指纹逐字节不变。
etf_b64(Term) ->
    base64:encode(term_to_binary(Term, [deterministic])).

group_pairs_wire(Groups) when is_list(Groups) ->
    Valid = lists:all(
        fun
            ({G, Ep}) -> is_integer(G) andalso is_integer(Ep);
            (_) -> false
        end,
        Groups
    ),
    case Valid of
        true -> [[G, Ep] || {G, Ep} <- Groups];
        false -> [invalid]
    end;
group_pairs_wire(_) ->
    [invalid].

lease_status_wire(active) -> <<"active">>;
lease_status_wire(revoked) -> <<"revoked">>;
lease_status_wire(B) when is_binary(B) -> B;
lease_status_wire(_) -> <<>>.

lease_key_wire({user, T, U}) ->
    #{<<"kind">> => <<"user">>, <<"tenant">> => T, <<"user">> => U};
lease_key_wire({Kind, T, U, Id}) when Kind =:= session; Kind =:= device ->
    #{<<"kind">> => atom_to_binary(Kind, utf8), <<"tenant">> => T, <<"user">> => U, <<"id">> => opaque_bin_wire(Id)};
lease_key_wire({relation, T, U, Peer}) ->
    #{<<"kind">> => <<"relation">>, <<"tenant">> => T, <<"user">> => U, <<"peer">> => Peer};
lease_key_wire(_) ->
    #{}.

grant_operation_wire({read, Key}) when is_binary(Key) ->
    #{<<"op">> => <<"read">>, <<"key">> => opaque_bin_wire(Key)};
grant_operation_wire({put, Key, Expected, Expires, Value}) when
    is_binary(Key), is_integer(Expires), is_binary(Value)
->
    #{
        <<"op">> => <<"put">>,
        <<"key">> => opaque_bin_wire(Key),
        <<"expected">> => grant_expected_wire(Expected),
        <<"expires_at">> => Expires,
        <<"value_b64">> => base64:encode(Value)
    };
grant_operation_wire(_) ->
    #{}.

grant_expected_wire(missing) ->
    #{<<"kind">> => <<"missing">>};
grant_expected_wire({grant, Expires, Value}) when is_binary(Value) ->
    #{
        <<"kind">> => <<"grant">>,
        <<"expires_at">> => Expires,
        <<"value_b64">> => base64:encode(Value)
    };
grant_expected_wire(_) ->
    #{}.

reminder_action(hold) -> <<"hold">>;
reminder_action(release) -> <<"release">>;
reminder_action(cancel) -> <<"cancel">>;
reminder_action(Other) when is_binary(Other) -> Other;
reminder_action(_) -> <<>>.

group_action_kind_bin(read) -> <<"read">>;
group_action_kind_bin(revoke) -> <<"revoke">>;
group_action_kind_bin(edit) -> <<"edit">>;
group_action_kind_bin(Bin) when is_binary(Bin) -> Bin;
group_action_kind_bin(_) -> <<>>.

group_action_request(Request) when is_map(Request) ->
    Base = #{
        <<"id">> => maps:get(id, Request, <<>>),
        <<"kind">> => group_action_kind_bin(maps:get(kind, Request, undefined)),
        <<"target">> => maps:get(target, Request, <<>>),
        <<"target_msg_id">> => maps:get(target_msg_id, Request, <<>>),
        <<"content">> => maps:get(content, Request, <<>>),
        <<"window_ms">> => maps:get(window_ms, Request, 0)
    },
    case maps:is_key(member_version, Request) orelse maps:is_key(read_msg_ids, Request) of
        true ->
            Base#{
                <<"member_version">> => maps:get(member_version, Request, 0),
                <<"read_msg_ids">> => maps:get(read_msg_ids, Request, [])
            };
        false ->
            Base
    end;
group_action_request(_) ->
    #{}.

mutation_request(#{kind := Kind} = Request) when is_atom(Kind) ->
    #{
        <<"kind">> => atom_to_binary(Kind, utf8),
        <<"target">> => maps:get(target, Request, <<>>),
        <<"request_id">> => maps:get(request_id, Request, <<>>),
        <<"content">> => maps:get(content, Request, <<>>)
    };
mutation_request(_) ->
    #{}.

-define(C2C_MUTATION_VERIFY_KEYS, [
    event_id,
    idempotency_key,
    partition_key,
    schema_version,
    event_type,
    producer_id,
    partition_seq,
    accepted_at_ms,
    request_time_ms
]).

%% payload 是 c2cmut 的 ETF 原二进制（非 UTF-8），wire 上走 payload_b64 纯 ASCII，
%% Journal decode_op 解码回原始字节；raw payload 不进 wire。
mutation_verify_event(Event) when is_map(Event) ->
    Base = pick(Event, ?C2C_MUTATION_VERIFY_KEYS),
    case maps:get(payload, Event, undefined) of
        P when is_binary(P) -> Base#{<<"payload_b64">> => base64:encode(P)};
        _ -> Base
    end;
mutation_verify_event(_) ->
    #{}.

%% infinity 交给 Journal 侧 deadline 上限；客户端等待另加余量。
timeout(infinity) ->
    ?WIRE_DEADLINE_MAX_MS;
timeout(Timeout) when is_integer(Timeout), Timeout > 0 ->
    Timeout.

aud(session) -> <<"session">>;
aud(c2c_send) -> <<"c2c_send">>.

-define(IDENTITY_KEYS, [tenant, actor, device, session]).
-define(C2C_KEYS, [subject]).
-define(PROOF_KEYS, [issued_at_ms, expires_at_ms, versions]).
-define(SESSION_VERSION_KEYS, [actor, device, session]).
-define(C2C_VERSION_KEYS, [subject, forward, reverse]).

%% lease proof：显式白名单重建（Journal 侧按精确键数校验）。
proof(Aud, Proof) ->
    Keys =
        case Aud of
            session -> ?IDENTITY_KEYS ++ ?PROOF_KEYS;
            c2c_send -> ?IDENTITY_KEYS ++ ?C2C_KEYS ++ ?PROOF_KEYS
        end,
    (opaque_lease_identity(pick(Proof, Keys)))#{<<"aud">> => aud(Aud), <<"versions">> => versions(Aud, Proof)}.

versions(Aud, #{versions := V}) when is_map(V) ->
    Keys =
        case Aud of
            session -> ?SESSION_VERSION_KEYS;
            c2c_send -> ?SESSION_VERSION_KEYS ++ ?C2C_VERSION_KEYS
        end,
    pick(V, Keys);
versions(_, _) ->
    #{}.

identity(Aud, Identity) ->
    Keys =
        case Aud of
            session -> ?IDENTITY_KEYS;
            c2c_send -> ?IDENTITY_KEYS ++ ?C2C_KEYS
        end,
    opaque_lease_identity(pick(Identity, Keys)).

%% The existing JSON reply convention already represents opaque non-UTF8
%% bytes using a single-key base64 object. Keep valid textual identifiers
%% byte-for-byte on the old wire; never replace an opaque Ra key with a hash.
opaque_bin_wire(B) when is_binary(B) ->
    case unicode:characters_to_binary(B, utf8, utf8) of
        U when is_binary(U) -> B;
        _ -> #{<<"$et_b64">> => base64:encode(B)}
    end;
opaque_bin_wire(Other) -> Other.

opaque_lease_identity(Map) ->
    lists:foldl(fun(Key, Acc) ->
        case maps:find(Key, Acc) of
            {ok, B} -> Acc#{Key := opaque_bin_wire(B)};
            error -> Acc
        end
    end, Map, [<<"device">>, <<"session">>]).

-define(EVENT_KEYS, [
    event_id,
    idempotency_key,
    partition_key,
    schema_version,
    event_type,
    producer_id,
    payload
]).

event(Event) ->
    pick(Event, ?EVENT_KEYS).

%% verify_recipient 的事件序列化：读回事件参与 canonical_hash 的字段
%%（含 partition_seq 与调度事件 not_before_ms，存在时才带），其余键丢弃。
%% verify_recipient event serialization: every field of the read-back event
%% (partition_seq included), unknown keys dropped.
-define(VERIFY_RECIPIENT_EVENT_KEYS, [
    event_id,
    idempotency_key,
    partition_key,
    partition_seq,
    schema_version,
    event_type,
    payload,
    not_before_ms
]).

verify_recipient_event(Event) ->
    pick(Event, ?VERIFY_RECIPIENT_EVENT_KEYS).

pick(Map, Keys) when is_map(Map) ->
    maps:fold(
        fun(K, V, Acc) -> Acc#{atom_to_binary(K, utf8) => V} end,
        #{},
        maps:with(Keys, Map)
    ).

%% ===================================================================
%% 回复 / Reply
%% ===================================================================

%% 还原 facade 的原生返回（{ok, Reply, ServerId} / {timeout, ServerId} /
%% {error, Reason}，与嵌入式模式逐字同形）。传输层失败（ok=false 且
%% result_unknown=false）是确定性拒绝；仅当 result_unknown=true 时结果未知，
%% 按 {timeout, undefined} 交还（客户端补上已知 ServerId），由调用方按原
%% 幂等键重试——与嵌入式模式的 ra 超时同义。
-spec reply(atom(), binary()) -> term().
reply(Op, Line) ->
    element(2, decode(Line, fun(_) -> Op end)).

%% 一次 JSON 解码同时得到请求 id 与还原结果（连接层据此路由到在途调用）。
%% op 由请求 id 反查：解析器返回 unknown 时只做通用结构还原。
-spec decode(binary(), fun((binary()) -> atom() | unknown)) -> {binary() | undefined, term()}.
decode(Line, Resolve) ->
    try json:decode(trim(Line)) of
        #{<<"v">> := ?PROTOCOL_VERSION, <<"req">> := ReqId} = Reply when is_binary(ReqId) ->
            {ReqId, restore_reply(Resolve(ReqId), Reply)};
        #{<<"v">> := ?PROTOCOL_VERSION} ->
            {undefined, {error, {journal_transport_bad_reply, no_request_id}}};
        #{<<"v">> := Other} ->
            {undefined, {error, {journal_transport_version, Other}}};
        _Other ->
            {undefined, {error, {journal_transport_bad_reply, truncated}}}
    catch
        _:_ -> {undefined, {error, {journal_transport_bad_reply, truncated}}}
    end.

restore_reply(Op, #{<<"ok">> := true, <<"result">> := Result}) ->
    restore_op(Op, Result);
restore_reply(_Op, #{<<"ok">> := false, <<"error">> := Code} = Reply) ->
    case maps:get(<<"result_unknown">>, Reply, false) of
        true -> {timeout, undefined};
        false -> {error, code(Code)}
    end;
restore_reply(_Op, _Reply) ->
    {error, {journal_transport_bad_reply, malformed}}.

trim(Line) ->
    string:trim(Line, both, "\r\n\t ").

%% leader_query 族的 Reply 带 {{Index, Term}, Value} 包装；其余按通用还原。
restore_op(projection_witness, Result) ->
    Result;
restore_op(Op, Result) when
    Op =:= projection_binding; Op =:= projection_progress; Op =:= projection_submit
->
    msg_journal_projection_remote:restore(Op, Result);
restore_op(Op, Result) when
    Op =:= overview;
    Op =:= list_partitions;
    Op =:= partition_head;
    Op =:= checkpoint_position
->
    case Result of
        [<<"ok">>, [[Idx, Term], Value], Server] when is_integer(Idx), is_integer(Term) ->
            {ok, {{Idx, Term}, leader_query_value(Op, Value)}, restore(Server)};
        _ ->
            restore(Result)
    end;
%% verify_recipient：机器 verify 返回 {ok, {Tenant, Recipient}}——普通 2 元
%% 组不在 TUPLE_TAGS，通用还原会留成 list，按 op 重建。
%% verify_recipient: the machine verify returns {ok, {Tenant, Recipient}} — a
%% plain 2-tuple outside TUPLE_TAGS that the generic restore leaves as a
%% list, so rebuild it per op.
restore_op(verify_recipient, Result) ->
    case Result of
        [<<"ok">>, [<<"ok">>, [Tenant, Recipient]], Server] when
            is_binary(Tenant), is_integer(Recipient)
        ->
            {ok, {ok, {Tenant, Recipient}}, restore(Server)};
        _ ->
            restore(Result)
    end;
%% c2c_projected_read_source_positions：返回 {ok, {ok, Source, [{MsgId, Seq}]}, Server}
%% —— 内部两元素元组不在 TUPLE_TAGS，通用还原会留成 list，按 op 重建。
%% c2c_projected_read_source_positions: returns {ok, {ok, Source, [{MsgId, Seq}]}, Server}
%% — the inner 2-tuples are not TUPLE_TAGS, so the generic restore leaves lists;
%% rebuild them per op.
restore_op(c2c_projected_read_source_positions, Result) ->
    case Result of
        [<<"ok">>, [<<"ok">>, Source, Positions], Server] when
            is_binary(Source), is_list(Positions)
        ->
            {ok, {ok, Source, [pos_entry(E) || E <- Positions]}, restore(Server)};
        _ ->
            restore(Result)
    end;
%% due_recipient_hints：{ok, {ok, [{Due, Id, Tenant, Recipient}]}, Server}；
%% Recipient 在 jsonable 中由原子/元组降为 binary/list，按有限标签精确还原。
restore_op(due_recipient_hints, Result) ->
    case Result of
        [<<"ok">>, [<<"ok">>, Hints], Server] when is_list(Hints) ->
            case hint_entries(Hints) of
                {ok, Restored} -> {ok, {ok, Restored}, restore(Server)};
                error -> restore(Result)
            end;
        _ ->
            restore(Result)
    end;
%% scheduled_recipient_holds：{ok, {ok, [{Id, {Recipient, Source, Token, Now}}], Last}, Server}
restore_op(scheduled_recipient_holds, Result) ->
    case Result of
        [<<"ok">>, [<<"ok">>, Holds, Last], Server] when is_list(Holds) ->
            case hold_entries(Holds) of
                {ok, Restored} -> {ok, {ok, Restored, restore(Last)}, restore(Server)};
                error -> restore(Result)
            end;
        _ ->
            restore(Result)
    end;
%% partition_owner：{ok, {ok, unowned | {active|retired, Epoch}}, Server}
%% 或 {ok, {error, Reason}, Server}；{active/retired, E} 不在 TUPLE_TAGS，
%% retired 也不在 STATE_TAGS，按 op 精确重建，不走通用 list 还原。
restore_op(partition_owner, Result) ->
    %% 原 is_list 守卫由 restore_owner_reply/1 的 catch-all error 兜底，等价。
    restore_via_reply(fun restore_owner_reply/1, Result);
%% expiring_grant：{ok, missing | ok | {grant, Expires, Value} | {error, Reason}, Server}。
%% 注意与多数写 op 不同：facade 外层是 {ok, Reply, Server} 而非 {ok, {ok, ...}, Server}，
%% 且 missing 必须还原成 atom missing 供 credential_warm 直接回填 {put, ..., Prior, ...}。
restore_op(expiring_grant, Result) ->
    restore_via_reply(fun restore_grant_reply/1, Result);
restore_op(_Op, Result) ->
    restore(Result).

%% 通用 {ok, Inner, Server} 还原骨架（原 partition_owner / expiring_grant 两处
%% 同构块抽取，elvis dont_repeat_yourself）：Reply 还原成功返回
%% {ok, Reply, Server}；还原失败（error）或形态不符一律按原语义回落整个
%% Result 透传。
restore_via_reply(RestoreFun, Result) ->
    case Result of
        [<<"ok">>, Inner, Server] ->
            case RestoreFun(Inner) of
                {ok, Reply} -> {ok, Reply, restore(Server)};
                error -> restore(Result)
            end;
        _ ->
            restore(Result)
    end.

restore_owner_reply([<<"ok">>, <<"unowned">>]) ->
    {ok, {ok, unowned}};
restore_owner_reply([<<"ok">>, [<<"active">>, Epoch]]) when is_integer(Epoch), Epoch > 0 ->
    {ok, {ok, {active, Epoch}}};
restore_owner_reply([<<"ok">>, [<<"retired">>, Epoch]]) when is_integer(Epoch), Epoch > 0 ->
    {ok, {ok, {retired, Epoch}}};
restore_owner_reply([<<"error">>, Reason]) ->
    {ok, {error, code(Reason)}};
restore_owner_reply(_) ->
    error.

restore_grant_reply(<<"missing">>) ->
    {ok, missing};
restore_grant_reply(<<"ok">>) ->
    {ok, ok};
restore_grant_reply([<<"grant">>, Expires, ValueJ]) when is_integer(Expires) ->
    case restore(ValueJ) of
        V when is_binary(V) -> {ok, {grant, Expires, V}};
        _ -> error
    end;
restore_grant_reply([<<"error">>, Reason]) ->
    {ok, {error, code(Reason)}};
restore_grant_reply(_) ->
    error.

hint_entries(L) ->
    entries_via(L, fun hint_entry/1).

hint_entry([Due, Id, Tenant, Rec]) when is_integer(Due), is_binary(Id), is_binary(Tenant) ->
    case hint_recipient(Rec) of
        {ok, R} -> {ok, {Due, Id, Tenant, R}};
        error -> error
    end;
hint_entry(_) ->
    error.

hint_recipient(Rec) when is_integer(Rec) ->
    {ok, Rec};
hint_recipient([<<"c2c_mutation">>, A, P]) when is_integer(A), is_integer(P) ->
    {ok, {c2c_mutation, A, P}};
hint_recipient([<<"wal_group">>, L]) when is_list(L) ->
    {ok, {wal_group, L}};
hint_recipient([<<"group_terminal">>, R]) when is_integer(R) ->
    {ok, {group_terminal, R}};
hint_recipient([<<"wal_recipient">>, R]) when is_integer(R) ->
    {ok, {wal_recipient, R}};
%% elvis no_throw：bad_hint 原以 throw 传播、由 hint_entries 捕获；改为返回值
%% 传播（error），对外结果逐字等价。
hint_recipient(_) ->
    error.

hold_entries(L) ->
    entries_via(L, fun hold_entry/1).

hold_entry([Id, [Recipient, Source, Token, Now]]) when
    is_binary(Id), is_integer(Recipient), is_binary(Source), is_binary(Token), is_integer(Now)
->
    {ok, {Id, {Recipient, Source, Token, Now}}};
%% elvis no_throw：bad_hold 原以 throw 传播；改为返回值传播，对外结果等价。
hold_entry(_) ->
    error.

%% 列表逐项还原（原 try/comprehension + throw 捕获的等价返回值形态）：
%% 任一项 error 即整体 error；顺序与原 comprehension 一致。
entries_via([E | Rest], Fun, Acc) ->
    case Fun(E) of
        {ok, V} -> entries_via(Rest, Fun, [V | Acc]);
        error -> error
    end;
entries_via([], _Fun, Acc) ->
    {ok, lists:reverse(Acc)}.

entries_via(L, Fun) ->
    entries_via(L, Fun, []).

%% list_partitions 返回 [Partition | {Partition, HighSeq}]：两元素且首位为
%% binary 的是元组，其余保持分区名。
leader_query_value(list_partitions, Value) when is_list(Value) ->
    [partition_entry(E) || E <- Value];
leader_query_value(_Op, Value) ->
    restore(Value).

pos_entry([Target, S]) when is_binary(Target), is_integer(S) ->
    {Target, S};
pos_entry([Target, <<"unavailable">>]) when is_binary(Target) ->
    {Target, unavailable};
pos_entry(Other) ->
    restore(Other).

partition_entry([Partition, HighSeq]) when is_binary(Partition), is_integer(HighSeq) ->
    {Partition, HighSeq};
partition_entry(Partition) ->
    Partition.

%% 通用结构还原：标签 list → 元组；server id；map 键原子化；其余原样。
%% Journal jsonable 对非 UTF-8 binary（如 c2cmut ETF payload）包的单键标记：
%% 还原回原始字节，保证 read_partition_page 读回的事件与机器端哈希逐字节一致。
%% Journal etf_success 对含多层普通元组的 facade 返回值直接编码完整 term：
%% 还原后即为 facade 原生返回（{ok, Reply, Server} 等），不再走结构重建。
%% 外层 try/catch 保证畸形字节只会回退到 map 结构还原，绝不使连接进程崩溃。
restore(#{<<"$etf_b64">> := B64} = Map) when map_size(Map) =:= 1, is_binary(B64) ->
    try base64:decode(B64) of
        Bin when is_binary(Bin), byte_size(Bin) =< 8388608 ->
            case decode_etf_safe(Bin) of
                '$etf_decode_error' -> restore_map(Map);
                Term -> Term
            end;
        _ ->
            restore_map(Map)
    catch
        _:_ -> restore_map(Map)
    end;
restore(#{<<"$et_b64">> := B64} = Map) when map_size(Map) =:= 1, is_binary(B64) ->
    try base64:decode(B64) of
        Bin when is_binary(Bin) -> Bin
    catch
        _:_ -> restore_map(Map)
    end;
restore(Map) when is_map(Map) ->
    restore_map(Map);
restore([Tag | _] = L) ->
    case lists:member(Tag, ?TUPLE_TAGS) of
        true -> restore_tuple(L);
        false -> restore_list(L)
    end;
restore(Value) ->
    Value.

decode_etf_safe(Bin) ->
    try
        binary_to_term(Bin, [safe])
    catch
        _:_ ->
            %% Server 节点 atom 可能尚未在本节点 atom 表：对端经 mTLS 认证，
            %% 兜底非 safe 解码；字节本身损坏时返回哨兵，绝不向外抛 badarg。
            try
                binary_to_term(Bin)
            catch
                _:_ -> '$etf_decode_error'
            end
    end.

restore_map(Map) ->
    maps:fold(
        fun(K, V, Acc) -> Acc#{key(K) => restore(V)} end,
        #{},
        Map
    ).

restore_list([<<"imboy_journal">>, Node]) ->
    {imboy_journal, node_name(Node)};
restore_list(L) ->
    [restore(E) || E <- L].

restore_tuple([<<"ok">>, State | Rest]) ->
    erlang:list_to_tuple([ok, state(State) | [restore(E) || E <- Rest]]);
restore_tuple([<<"error">> | Rest]) ->
    erlang:list_to_tuple([error | [code(E) || E <- Rest]]);
restore_tuple([<<"timeout">> | Rest]) ->
    erlang:list_to_tuple([timeout | [restore(E) || E <- Rest]]);
restore_tuple([<<"journal_unavailable">> | Rest]) ->
    erlang:list_to_tuple([journal_unavailable | [restore(E) || E <- Rest]]).

state(State) ->
    case lists:member(State, ?STATE_TAGS) of
        true -> binary_to_atom(State, utf8);
        false -> restore(State)
    end.

%% 键只按 journal 数据键白名单还原（msg_journal_transport_keys）。不用
%% binary_to_existing_atom：那取决于本节点的模块加载时序——真实节点上
%% cutover Mapping 的键曾因调用方模块尚未加载而留成 binary。白名单外的键
%% 保持 binary，契约漂移显式暴露。
key(K) when is_binary(K) ->
    msg_journal_transport_keys:to_atom(K);
key(K) ->
    K.

%% 错误码经 mTLS 认证对端返回，仍是有限集合；长度与字符集受限后才创建原子。
code(Code) when is_binary(Code), byte_size(Code) > 0, byte_size(Code) =< ?MAX_ERROR_CODE_BYTES ->
    case lowercase_snake(Code) of
        true -> binary_to_atom(Code, utf8);
        false -> Code
    end;
code(Other) ->
    restore(Other).

node_name(Node) when
    is_binary(Node), byte_size(Node) > 0, byte_size(Node) =< ?MAX_NODE_NAME_BYTES
->
    binary_to_atom(Node, utf8);
node_name(Other) ->
    Other.

lowercase_snake(Code) ->
    lists:all(
        fun(C) -> (C >= $a andalso C =< $z) orelse (C >= $0 andalso C =< $9) orelse C =:= $_ end,
        binary_to_list(Code)
    ).
