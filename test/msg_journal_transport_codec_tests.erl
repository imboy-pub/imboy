-module(msg_journal_transport_codec_tests).

%%% 独立 Journal 窄传输客户端的线编解码契约（msg_journal_transport_codec）。
%%%
%%% fixture 来源：2026-12-24 journal 候选 52ddcdd 的 named 节点
%%% `uirv1journal@127.0.0.1:19443` 经 mTLS wire 返回的真实 Ra 结果
%%% （/private/tmp/uirv1/logs/probe-final.log）。本文件锁定的事实：
%%%   - wire 回包还原成 imboy_journal facade 的原生返回形状，调用方的
%%%     模式匹配（含 msg_journal_writer:normalize_append_result/3）与
%%%     嵌入式模式逐字一致；
%%%   - {timeout, ServerId}（facade 层 ra 超时）归一为 outcome_unknown，
%%%     即 UNKNOWN 语义——调用方按原幂等键重试；
%%%   - 请求编码可被 journal 侧 imboy_journal_transport:decode_op/3 接受
%%%     并重建出原参数（两仓真实代码互操作，非 mock）；
%%%   - 还原不创建原子：未加载的 map 键保持 binary；错误码长度与字符集受限。
-include_lib("eunit/include/eunit.hrl").

-define(NODE, 'uirv1journal@127.0.0.1').
-define(SERVER, {imboy_journal, ?NODE}).

%% ===================================================================
%% fixture：named 节点实测回包的 result 片段
%% ===================================================================

result(health) ->
    <<"[\"ok\",[[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>;
result(ensure_lease_versions) ->
    <<"[\"ok\",[\"ok\",{\"actor\":1,\"device\":1,\"forward\":1,\"reverse\":1,\"session\":1,\"subject\":1}],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>;
result(activate_partition_cutover) ->
    <<"[\"ok\",[\"ok\",{\"conv_start_seq\":1,\"cutover_epoch\":1,\"journal_start_seq\":1,\"legacy_high_water_seq\":0,\"partition_key\":\"c2c:900001:900002\",\"tenant\":\"uirv1-tenant\"}],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>;
result(check_c2c_lease) ->
    <<"[\"ok\",\"ok\",[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>;
result(append_duplicate) ->
    <<"[\"ok\",[\"ok\",\"duplicate\",\"uirv1-probe-event-1\",\"c2c:900001:900002\",2],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>;
result(replay) ->
    <<"[\"ok\",[\"ok\",[],false],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>;
result(get_event) ->
    <<"[\"ok\",[\"ok\",{\"event_id\":\"uirv1-probe-event-1\",\"event_type\":\"message.c2c.accepted\",\"idempotency_key\":\"uirv1-producer-1/probe-event-1\",\"partition_key\":\"c2c:900001:900002\",\"partition_seq\":2,\"payload\":\"{\\\"probe\\\":true}\",\"producer_id\":\"900001\",\"schema_version\":1}],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]">>.

line(ReqId, Name) ->
    <<"{\"v\":1,\"req\":\"", ReqId/binary, "\",\"ok\":true,\"result\":", (result(Name))/binary,
        "}\n">>.

%% 合成回包（按 facade / ra 返回契约构造）。
syn(Result) ->
    <<"{\"req\":\"r-2\",\"ok\":true,\"v\":1,\"result\":", Result/binary, "}\n">>.

srv() ->
    <<"[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]">>.

fail(Code, Unknown) ->
    U =
        case Unknown of
            true -> <<"true">>;
            false -> <<"false">>
        end,
    <<"{\"v\":1,\"req\":\"r-9\",\"ok\":false,\"error\":\"", Code/binary, "\",\"result_unknown\":",
        U/binary, "}\n">>.

%% ===================================================================
%% 真实回包还原
%% ===================================================================

live_replies_restore_test_() ->
    [
        ?_assertEqual(
            {ok, [{imboy_journal, ?NODE}], ?SERVER},
            msg_journal_transport_codec:reply(health, line(<<"r-1">>, health))
        ),
        ?_assertEqual(
            {ok,
                {ok, #{
                    actor => 1, device => 1, forward => 1, reverse => 1, session => 1, subject => 1
                }},
                ?SERVER},
            msg_journal_transport_codec:reply(
                ensure_lease_versions, line(<<"r-1">>, ensure_lease_versions)
            )
        ),
        ?_assertEqual(
            {ok,
                {ok, #{
                    conv_start_seq => 1,
                    cutover_epoch => 1,
                    journal_start_seq => 1,
                    legacy_high_water_seq => 0,
                    partition_key => <<"c2c:900001:900002">>,
                    tenant => <<"uirv1-tenant">>
                }},
                ?SERVER},
            msg_journal_transport_codec:reply(
                activate_partition_cutover, line(<<"r-1">>, activate_partition_cutover)
            )
        ),
        ?_assertEqual(
            {ok, ok, ?SERVER},
            msg_journal_transport_codec:reply(check_c2c_lease, line(<<"r-1">>, check_c2c_lease))
        ),
        ?_assertEqual(
            {ok, {ok, duplicate, <<"uirv1-probe-event-1">>, <<"c2c:900001:900002">>, 2}, ?SERVER},
            msg_journal_transport_codec:reply(
                append_if_owner_and_lease, line(<<"r-1">>, append_duplicate)
            )
        ),
        ?_assertEqual(
            {ok, {ok, [], false}, ?SERVER},
            msg_journal_transport_codec:reply(c2c_replay_refs, line(<<"r-1">>, replay))
        ),
        ?_assertEqual(
            {ok,
                {ok, #{
                    event_id => <<"uirv1-probe-event-1">>,
                    event_type => <<"message.c2c.accepted">>,
                    idempotency_key => <<"uirv1-producer-1/probe-event-1">>,
                    partition_key => <<"c2c:900001:900002">>,
                    partition_seq => 2,
                    payload => <<"{\"probe\":true}">>,
                    producer_id => <<"900001">>,
                    schema_version => 1
                }},
                ?SERVER},
            msg_journal_transport_codec:reply(get_event, line(<<"r-1">>, get_event))
        )
    ].

%% SERVER_ACK 边界：线还原结果经 msg_journal_writer 的同一归一入口。
writer_normalize_is_identical_test_() ->
    Dec = fun(Line) -> msg_journal_transport_codec:reply(append_if_owner_and_lease, Line) end,
    Committed = Dec(
        syn(<<"[\"ok\",[\"ok\",\"committed\",\"e-1\",\"c2c:1:2\",1],", (srv())/binary, "]">>)
    ),
    Duplicate = Dec(line(<<"r-1">>, append_duplicate)),
    LeaseRefused = Dec(
        syn(<<"[\"ok\",[\"error\",\"lease_fence_mismatch\"],", (srv())/binary, "]">>)
    ),
    RaTimeout = Dec(syn(<<"[\"timeout\",", (srv())/binary, "]">>)),
    [
        ?_assertEqual(
            {ok, new, <<"c2c:1:2">>, 1},
            msg_journal_writer:normalize_append_result(Committed, <<"e-1">>, <<"c2c:1:2">>)
        ),
        ?_assertEqual(
            {ok, duplicate, <<"c2c:900001:900002">>, 2},
            msg_journal_writer:normalize_append_result(
                Duplicate, <<"uirv1-probe-event-1">>, <<"c2c:900001:900002">>
            )
        ),
        ?_assertEqual(
            {error, lease_fence_mismatch},
            msg_journal_writer:normalize_append_result(LeaseRefused, <<"e-1">>, <<"c2c:1:2">>)
        ),
        %% UNKNOWN：wire 上看到的 facade 层超时与断链同义，归一为 outcome_unknown。
        ?_assertEqual(
            {error, outcome_unknown},
            msg_journal_writer:normalize_append_result(RaTimeout, <<"e-1">>, <<"c2c:1:2">>)
        )
    ].

%% ===================================================================
%% 合成形状：各 op 的 facade 返回
%% ===================================================================

shape_replies_test_() ->
    S = srv(),
    C = fun(Op, Result) -> msg_journal_transport_codec:reply(Op, syn(Result)) end,
    [
        ?_assertEqual(
            {ok, {ok, unowned}, ?SERVER},
            C(partition_cutover, <<"[\"ok\",[\"ok\",\"unowned\"],", S/binary, "]">>)
        ),
        ?_assertEqual(
            {ok, {ok, checkpointed, 42}, ?SERVER},
            C(checkpoint, <<"[\"ok\",[\"ok\",\"checkpointed\",42],", S/binary, "]">>)
        ),
        ?_assertEqual(
            {ok, {ok, committed, <<"t-1">>, <<"p">>, 3}, ?SERVER},
            C(
                append_c2c_message_ack,
                <<"[\"ok\",[\"ok\",\"committed\",\"t-1\",\"p\",3],", S/binary, "]">>
            )
        ),
        ?_assertEqual(
            {ok, [<<"d1">>, <<"d2">>], ?SERVER},
            C(confirmed_c2c_devices, <<"[\"ok\",[\"d1\",\"d2\"],", S/binary, "]">>)
        ),
        ?_assertEqual(
            {ok, {error, not_found}, ?SERVER},
            C(get_event, <<"[\"ok\",[\"error\",\"not_found\"],", S/binary, "]">>)
        ),
        ?_assertEqual(
            {ok, {error, ambiguous_c2c_ack_target}, ?SERVER},
            C(
                append_c2c_message_ack,
                <<"[\"ok\",[\"error\",\"ambiguous_c2c_ack_target\"],", S/binary, "]">>
            )
        ),
        %% ra:leader_query 的 {{Index, Term}, Value} 包装
        ?_assertEqual(
            {ok,
                {{16, 3}, #{
                    required_consumers => [<<"pg_projector">>], idempotency_watermark => <<"ok">>
                }}, ?SERVER},
            C(
                overview,
                <<"[\"ok\",[[16,3],{\"required_consumers\":[\"pg_projector\"],\"idempotency_watermark\":\"ok\"}],",
                    S/binary, "]">>
            )
        ),
        ?_assertEqual(
            {ok, {{16, 3}, 5}, ?SERVER}, C(partition_head, <<"[\"ok\",[[16,3],5],", S/binary, "]">>)
        ),
        ?_assertEqual(
            {ok, {{16, 3}, 0}, ?SERVER},
            C(checkpoint_position, <<"[\"ok\",[[16,3],0],", S/binary, "]">>)
        ),
        ?_assertEqual(
            {ok, {{16, 3}, [<<"c2c:1:2">>, {<<"c2c:3:4">>, 7}]}, ?SERVER},
            C(list_partitions, <<"[\"ok\",[[16,3],[\"c2c:1:2\",[\"c2c:3:4\",7]]],", S/binary, "]">>)
        ),
        %% read_partition_page：wal_read_command 的 {ok, {ok, Events}, ServerId}
        ?_assertMatch(
            {ok, {ok, [#{event_id := <<"e-1">>, partition_seq := 1}]}, ?SERVER},
            C(
                read_partition_page,
                <<"[\"ok\",[\"ok\",[{\"event_id\":\"e-1\",\"partition_seq\":1,\"payload\":\"{}\"}]],",
                    S/binary, "]">>
            )
        )
    ].

%% ===================================================================
%% 传输层失败与协议头
%% ===================================================================

transport_failures_test_() ->
    R = fun(Op, Line) -> msg_journal_transport_codec:reply(Op, Line) end,
    [
        ?_assertEqual({error, unknown_op}, R(health, fail(<<"unknown_op">>, false))),
        ?_assertEqual({error, bad_version}, R(health, fail(<<"bad_version">>, false))),
        ?_assertEqual({error, bad_request}, R(health, fail(<<"bad_request">>, false))),
        ?_assertEqual({error, rate_limited}, R(health, fail(<<"rate_limited">>, false))),
        ?_assertEqual({error, too_large}, R(health, fail(<<"too_large">>, false))),
        ?_assertEqual({error, role_refused}, R(health, fail(<<"role_refused">>, false))),
        %% result_unknown：请求可能已被提交，必须按 UNKNOWN 交还。
        ?_assertEqual(
            {timeout, undefined}, R(append_if_owner_and_lease, fail(<<"op_failed">>, true))
        ),
        ?_assertEqual(
            {error, {journal_transport_version, 99}},
            R(health, <<"{\"v\":99,\"req\":\"r\",\"ok\":true,\"result\":[]}">>)
        ),
        ?_assertEqual(
            {error, {journal_transport_bad_reply, truncated}},
            R(health, <<"{\"v\":1,\"req\":\"r\",\"ok\":tr">>)
        ),
        ?_assertEqual(
            {error, {journal_transport_bad_reply, truncated}},
            R(health, <<"not json at all">>)
        )
    ].

%% ===================================================================
%% 安全边界：还原不创建原子
%% ===================================================================

restore_creates_no_atoms_test_() ->
    UnknownKey = <<"zz_uirv1_key_that_no_module_loads_xyz">>,
    Line = syn(<<"[\"ok\",[\"ok\",{\"", UnknownKey/binary, "\":1}],", (srv())/binary, "]">>),
    {ok, {ok, Map}, ?SERVER} = msg_journal_transport_codec:reply(partition_cutover, Line),
    [
        ?_assertEqual(UnknownKey, msg_journal_transport_keys:to_atom(UnknownKey)),
        ?_assert(maps:is_key(UnknownKey, Map)),
        ?_assertEqual(1, maps:get(UnknownKey, Map))
    ].

%% 键还原走 journal 数据键白名单，不依赖本节点的模块加载时序：live 测试里
%% cutover Mapping 的四个序号键曾因调用方模块尚未加载而留成 binary，调用方
%% 的 #{cutover_epoch := Epoch} 直接匹配失败。
cutover_mapping_keys_restore_without_load_order_test_() ->
    Mapping = <<
        "{\"conv_start_seq\":1,\"cutover_epoch\":1,\"journal_start_seq\":1,"
        "\"legacy_high_water_seq\":0,\"partition_key\":\"c2c:1:2\",\"tenant\":\"t\"}"
    >>,
    Line = syn(<<"[\"ok\",[\"ok\",", Mapping/binary, "],", (srv())/binary, "]">>),
    {ok, {ok, Restored}, ?SERVER} = msg_journal_transport_codec:reply(partition_cutover, Line),
    #{cutover_epoch := Epoch, journal_start_seq := Start, conv_start_seq := Base} = Restored,
    [
        ?_assertEqual(6, map_size(Restored)),
        ?_assertEqual(
            [
                conv_start_seq,
                cutover_epoch,
                journal_start_seq,
                legacy_high_water_seq,
                partition_key,
                tenant
            ],
            lists:sort(maps:keys(Restored))
        ),
        ?_assertEqual({1, 1, 1}, {Epoch, Start, Base})
    ].

error_codes_are_bounded_test_() ->
    R = fun(Code) -> msg_journal_transport_codec:reply(health, fail(Code, false)) end,
    Long = binary:copy(<<"a">>, 65),
    [
        ?_assertEqual({error, idempotency_conflict}, R(<<"idempotency_conflict">>)),
        ?_assertEqual({error, <<"Not-A-Code!">>}, R(<<"Not-A-Code!">>)),
        ?_assertEqual({error, Long}, R(Long)),
        ?_assertEqual({error, <<>>}, R(<<>>))
    ].

%% ===================================================================
%% 请求编码：与 journal 侧 decode_op/3 互操作（deps 内真实代码）
%% ===================================================================

c2c_proof() ->
    #{
        aud => c2c_send,
        tenant => <<"uirv1-tenant">>,
        actor => 900001,
        device => <<"uirv1-device-1">>,
        session => <<"uirv1-session-1">>,
        subject => 900002,
        issued_at_ms => 1000,
        expires_at_ms => 61000,
        versions => #{
            actor => 1, device => 1, session => 1, subject => 1, forward => 1, reverse => 1
        },
        %% 调用方可能附带的状态：绝不进 wire（Journal 侧按精确键数校验）。
        lease_epoch => 7
    }.

session_proof() ->
    #{
        aud => session,
        tenant => <<"uirv1-tenant">>,
        actor => 900001,
        device => <<"uirv1-device-1">>,
        session => <<"uirv1-session-1">>,
        issued_at_ms => 1000,
        expires_at_ms => 61000,
        versions => #{actor => 2, device => 3, session => 4}
    }.

c2c_identity() ->
    #{
        tenant => <<"uirv1-tenant">>,
        actor => 900001,
        device => <<"uirv1-device-1">>,
        session => <<"uirv1-session-1">>,
        subject => 900002
    }.

session_identity() ->
    #{
        tenant => <<"uirv1-tenant">>,
        actor => 900001,
        device => <<"uirv1-device-1">>,
        session => <<"uirv1-session-1">>
    }.

c2c_event() ->
    #{
        event_id => <<"uirv1-probe-event-9">>,
        idempotency_key => <<"uirv1-producer-1/probe-event-9">>,
        partition_key => <<"c2c:900001:900002">>,
        schema_version => 1,
        event_type => <<"message.c2c.accepted">>,
        producer_id => <<"900001">>,
        payload => <<"{\"a\":1}">>
    }.

wire_c2c_proof() ->
    maps:remove(lease_epoch, c2c_proof()).

decode_request(Line) ->
    #{<<"v">> := 1, <<"req">> := ReqId, <<"op">> := Op, <<"args">> := Args} =
        json:decode(string:trim(Line, both, "\n")),
    {ReqId, Op, Args}.

%% 每个白名单 op：编码 → journal 侧 decode_op 接受 → 重建出的调用与原参数一致
%% （journal 侧在调用尾部追加 deadline，比较时按原参数 arity 对齐前缀）。
journal_side(Op, Args, ExpectedCall) ->
    Line = msg_journal_transport_codec:request(<<"r-7">>, Op, Args),
    {_, OpBin, WArgs} = decode_request(Line),
    case imboy_journal_transport:decode_op(OpBin, WArgs, 5000) of
        {ok, Call} ->
            Prefix = lists:sublist(tuple_to_list(Call), tuple_size(ExpectedCall)),
            case list_to_tuple(Prefix) =:= ExpectedCall of
                true -> {ok, Call};
                false -> {mismatch, Op, ExpectedCall, Call}
            end;
        Other ->
            {journal_refused, Op, Other}
    end.

journal_side_accepts_every_op_test_() ->
    Identity = maps:remove(aud, c2c_proof()),
    SIdentity = maps:remove(aud, session_proof()),
    Partition = <<"c2c:900001:900002">>,
    Cases = [
        {health, [], {health}},
        {overview, [], {overview}},
        {list_partitions, [], {list_partitions}},
        {check_c2c_lease, [c2c_proof(), 900], {check_c2c_lease, wire_c2c_proof(), 900}},
        {check_session_lease, [session_proof(), 700], {check_session_lease, session_proof(), 700}},
        {ensure_lease_versions, [c2c_send, Identity, 800],
            {ensure_lease_versions, c2c_send, c2c_identity()}},
        {current_lease_versions, [session, SIdentity, 600],
            {current_lease_versions, session, session_identity()}},
        {
            activate_partition_cutover,
            [Partition, <<"uirv1-tenant">>, 3, 10, 4, 9, 500],
            {activate_partition_cutover, Partition, <<"uirv1-tenant">>, 3, 10, 4, 9}
        },
        {partition_cutover, [Partition, 700], {partition_cutover, Partition}},
        {partition_head, [Partition, 700], {partition_head, Partition}},
        {read_partition_page, [Partition, 5, 200, 250], {read_partition_page, Partition, 5, 200}},
        {
            checkpoint_position,
            [<<"postgres-projector-v1">>, <<"c2c:1:2">>],
            {checkpoint_position, <<"postgres-projector-v1">>, <<"c2c:1:2">>}
        },
        {checkpoint, [<<"c1">>, <<"c2c:1:2">>, 42, 300], {checkpoint, <<"c1">>, <<"c2c:1:2">>, 42}},
        {
            append_if_owner_and_lease,
            [c2c_event(), 3, c2c_proof(), 900],
            {append_owned_c2c, c2c_event(), 3, wire_c2c_proof()}
        },
        {c2c_replay_refs, [session_proof(), 5, 40, 400], {c2c_replay_refs, session_proof(), 5, 40}},
        {
            confirmed_c2c_devices,
            [<<"t-1">>, <<"tn">>, 900002, [<<"d1">>, <<"d2">>], 100],
            {confirmed_c2c_devices, <<"t-1">>, <<"tn">>, 900002, [<<"d1">>, <<"d2">>]}
        },
        {append_c2c_message_ack, [<<"m-1">>, session_proof(), 350],
            {append_c2c_message_ack, <<"m-1">>, session_proof()}},
        {
            append_recipient,
            [
                <<"uirv1-tenant">>,
                900002,
                <<"uirv1-m-9">>,
                <<"{\"from_id\":900001,\"action\":\"friend_apply\"}">>,
                400
            ],
            {append_recipient, <<"uirv1-tenant">>, 900002, <<"uirv1-m-9">>,
                <<"{\"from_id\":900001,\"action\":\"friend_apply\"}">>}
        },
        {
            verify_recipient,
            [verify_recipient_event(), 400],
            {verify_recipient, verify_recipient_event()}
        },
        {get_event, [<<"e-1">>, 500], {get_event, <<"e-1">>}}
    ],
    [?_assertMatch({ok, _}, journal_side(Op, Args, Expected)) || {Op, Args, Expected} <- Cases].

request_envelope_test_() ->
    Line = msg_journal_transport_codec:request(<<"r-1">>, health, []),
    {<<"r-1">>, <<"health">>, WArgs} = decode_request(Line),
    [
        ?_assertEqual(<<"\n">>, binary:part(Line, {byte_size(Line), -1})),
        ?_assertEqual(#{}, WArgs),
        %% 单行帧：恰好一个 LF，且在行尾。
        ?_assertEqual(2, length(binary:split(Line, <<"\n">>, [global]))),
        ?_assertEqual(<<>>, lists:last(binary:split(Line, <<"\n">>, [global])))
    ].

request_carries_exact_proof_shape_test_() ->
    {_, _, #{<<"proof">> := P, <<"timeout_ms">> := T}} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, check_c2c_lease, [c2c_proof(), 900])
        ),
    {_, _, #{<<"proof">> := SP}} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, check_session_lease, [
                session_proof(), 900
            ])
        ),
    {_, _, #{<<"timeout_ms">> := InfT}} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, check_session_lease, [
                session_proof(), infinity
            ])
        ),
    [
        ?_assertEqual(900, T),
        ?_assertEqual(9, map_size(P)),
        ?_assertEqual(6, map_size(maps:get(<<"versions">>, P))),
        ?_assertNot(maps:is_key(<<"lease_epoch">>, P)),
        ?_assertEqual(8, map_size(SP)),
        ?_assertEqual(3, map_size(maps:get(<<"versions">>, SP))),
        %% infinity 落到 Journal 侧 deadline 上限。
        ?_assertEqual(5000, InfT)
    ].

request_drops_reserved_event_fields_test_() ->
    %% machine 的 validate_event 把 partition_seq/raft_index 视为 reserved_field。
    Dirty = (c2c_event())#{partition_seq => 99, raft_index => 99},
    {_, _, #{<<"event">> := E}} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, append_if_owner_and_lease, [
                Dirty, 1, c2c_proof(), 500
            ])
        ),
    [
        ?_assertEqual(7, map_size(E)),
        ?_assertNot(maps:is_key(<<"partition_seq">>, E)),
        ?_assertNot(maps:is_key(<<"raft_index">>, E))
    ].

%% ===================================================================
%% append_device_ack（类型受限追加）
%% ===================================================================

device_ack_payload_map() ->
    #{
        <<"env">> => <<"pro">>,
        <<"uid">> => 900001,
        <<"did">> => <<"uirv1-device-1">>,
        <<"partition_key">> => <<"c2c:900001:900002">>,
        <<"applied_seq">> => 5,
        <<"last_event_id">> => <<"uirv1-m-9">>,
        <<"protocol_version">> => 1,
        <<"committed_observed">> => 3
    }.

device_ack_event() ->
    EventId = <<"devack:900001:14:uirv1-device-1:c2c:900001:900002:5">>,
    #{
        event_id => EventId,
        idempotency_key => EventId,
        partition_key => <<"devack:900001:uirv1-device-1">>,
        schema_version => 1,
        event_type => <<"sync.device_ack.v1">>,
        producer_id => <<"device_ack_service">>,
        payload => iolist_to_binary(json:encode(device_ack_payload_map()))
    }.

expected_wire_device_ack_event() ->
    (device_ack_event())#{payload := device_ack_payload_map()}.

%% journal 侧重建的事件 payload 是 JSON binary，比较前解码回 map。
journal_side_accepts_append_device_ack_test_() ->
    Line = msg_journal_transport_codec:request(
        <<"r-9">>,
        append_device_ack,
        [session_proof(), device_ack_event(), device_ack_payload_map(), 400]
    ),
    {_, OpBin, WArgs} = decode_request(Line),
    {ok, {append_device_ack, _, Event, 400}} =
        imboy_journal_transport:decode_op(OpBin, WArgs, 5000),
    Restored = Event#{payload := json:decode(maps:get(payload, Event))},
    [
        ?_assertEqual(
            maps:remove(payload, expected_wire_device_ack_event()),
            maps:remove(payload, Restored)
        ),
        ?_assertEqual(
            maps:get(payload, expected_wire_device_ack_event()),
            maps:get(payload, Restored)
        )
    ].

request_carries_device_ack_scalars_test_() ->
    {_, _, #{<<"proof">> := P, <<"payload">> := Scalars, <<"timeout_ms">> := T}} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, append_device_ack, [
                session_proof(), device_ack_event(), device_ack_payload_map(), 400
            ])
        ),
    [
        ?_assertEqual(8, map_size(P)),
        ?_assertEqual(3, map_size(maps:get(<<"versions">>, P))),
        ?_assertEqual(device_ack_payload_map(), Scalars),
        ?_assertEqual(400, T)
    ].

request_carries_recipient_scalars_test_() ->
    {_, _, #{
        <<"tenant">> := T,
        <<"recipient">> := R,
        <<"source">> := S,
        <<"payload">> := P,
        <<"timeout_ms">> := Timeout
    }} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, append_recipient, [
                <<"uirv1-tenant">>,
                900002,
                <<"uirv1-m-9">>,
                <<"{\"from_id\":900001,\"action\":\"friend_apply\"}">>,
                400
            ])
        ),
    [
        ?_assertEqual(<<"uirv1-tenant">>, T),
        ?_assertEqual(900002, R),
        ?_assertEqual(<<"uirv1-m-9">>, S),
        ?_assertEqual(<<"{\"from_id\":900001,\"action\":\"friend_apply\"}">>, P),
        ?_assertEqual(400, Timeout)
    ].

%% ===================================================================
%% verify_recipient（投影前机器校验）
%% ===================================================================

verify_recipient_event() ->
    #{
        event_id => <<"s2cnotice:AB">>,
        idempotency_key => <<"s2cnotice:AB">>,
        partition_key => <<"s2cnotice:92">>,
        partition_seq => 1,
        schema_version => 1,
        event_type => <<"delivery.recipient.v1">>,
        payload => <<"{\"from_id\":900001}">>
    }.

%% partition_seq 必须上 wire（机器哈希含该键之外的全部字段——event/1 会把它
%% 当 reserved 丢掉，verify_recipient 事件序列化不能复用它）。
%% partition_seq must go on the wire: the machine hash covers every other
%% field, and event/1 would drop partition_seq as reserved — the verify event
%% serialization cannot reuse it.
request_carries_full_verify_event_test_() ->
    {_, _, #{<<"event">> := E, <<"timeout_ms">> := T}} =
        decode_request(
            msg_journal_transport_codec:request(<<"r-1">>, verify_recipient, [
                verify_recipient_event(), 400
            ])
        ),
    [
        ?_assertEqual(7, map_size(E)),
        ?_assertEqual(1, maps:get(<<"partition_seq">>, E)),
        ?_assertEqual(<<"s2cnotice:AB">>, maps:get(<<"event_id">>, E)),
        ?_assertEqual(400, T)
    ].

%% 机器 verify 的 {Tenant, Recipient} 普通元组按 op 重建（通用还原留成 list）。
reply_restores_verify_recipient_tuple_test_() ->
    Server = [<<"imboy_journal">>, <<"uirv1journal@127.0.0.1">>],
    Line = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-1\",\"result\":">>,
        json:encode([<<"ok">>, [<<"ok">>, [<<"uirv1-tenant">>, 900002]], Server]),
        <<",\"result_unknown\":false}">>
    ]),
    ?_assertEqual(
        {<<"r-1">>,
            {ok, {ok, {<<"uirv1-tenant">>, 900002}}, {imboy_journal, 'uirv1journal@127.0.0.1'}}},
        msg_journal_transport_codec:decode(Line, fun(_) -> verify_recipient end)
    ).

%% ===================================================================
%% C2C read/ack action 与 c2cmut: 四件套
%% ===================================================================

c2c_action_payload_map() ->
    #{
        <<"env">> => <<"pro">>,
        <<"uid">> => 900001,
        <<"did">> => <<"uirv1-device-1">>,
        <<"peer">> => 900002,
        <<"action">> => <<"read">>,
        <<"partition_key">> => <<"act:900001:900002">>,
        <<"msg_ids">> => [<<"m-1">>, <<"m-2">>],
        <<"read_at">> => 1700000000000,
        <<"judged_at">> => 1700000000001,
        <<"correlation">> => <<"corr-1">>
    }.

c2c_action_local_event() ->
    EventId = <<"act:900001:900002:read:batch:5b3a">>,
    #{
        event_id => EventId,
        idempotency_key => EventId,
        partition_key => <<"act:900001:900002">>,
        schema_version => 1,
        event_type => <<"message.c2c.action.v1">>,
        producer_id => <<"c2c_action_service">>,
        payload => jsone:encode(c2c_action_payload_map())
    }.

c2c_mutation_read_request() ->
    #{
        kind => read,
        target => [<<"m-1">>, <<"m-2">>],
        request_id => <<"req-mut-1">>,
        content => <<>>
    }.

c2c_mutation_edit_request() ->
    #{
        kind => edit,
        target => <<"m-1">>,
        request_id => <<"req-mut-2">>,
        content => <<"hello-edit">>
    }.

c2c_mutation_verify_event() ->
    #{
        event_id => binary:copy(<<"c2cmut:">>, 1),
        idempotency_key => binary:copy(<<"c2cmut:">>, 1),
        partition_key => <<"c2cmut:900001:900002">>,
        partition_seq => 7,
        schema_version => 1,
        event_type => <<"message.c2c.mutation.v1">>,
        producer_id => <<"c2c_mutation_service">>,
        payload => term_to_binary({read, lists:seq(1, 120)}),
        accepted_at_ms => 1700000000100
    }.

journal_side_accepts_append_c2c_action_test_() ->
    Payload = c2c_action_payload_map(),
    Line = msg_journal_transport_codec:request(
        <<"r-21">>,
        append_c2c_action,
        [session_proof(), c2c_action_local_event(), Payload, 400]
    ),
    {_, OpBin, WArgs} = decode_request(Line),
    {ok, {append_c2c_action, _, Event, 400}} =
        imboy_journal_transport:decode_op(OpBin, WArgs, 5000),
    DecodedPayload = json:decode(maps:get(payload, Event)),
    [
        ?_assertEqual(<<"act:900001:900002">>, maps:get(partition_key, Event)),
        ?_assertEqual(<<"message.c2c.action.v1">>, maps:get(event_type, Event)),
        %% batch 多目标：event id 的 target 槽是排序去重目标集的 sha256（非占位 id）
        ?_assertMatch(
            <<"act:900001:900002:read:batch:", _:64/binary>>,
            maps:get(event_id, Event)
        ),
        ?_assertEqual(Payload, DecodedPayload),
        ?_assertEqual(Payload, maps:get(<<"payload">>, WArgs))
    ].

journal_side_accepts_append_c2c_mutation_test_() ->
    Cases = [
        {c2c_mutation_read_request(), read},
        {c2c_mutation_edit_request(), edit},
        {
            #{kind => revoke, target => <<"m-1">>, request_id => <<"req-mut-3">>, content => <<>>},
            revoke
        }
    ],
    [
        begin
            Line = msg_journal_transport_codec:request(
                <<"r-22">>,
                append_c2c_mutation,
                [3, Req, c2c_proof(), 450]
            ),
            {_, OpBin, WArgs} = decode_request(Line),
            case imboy_journal_transport:decode_op(OpBin, WArgs, 5000) of
                {ok, {append_c2c_mutation, 3, R, Proof, 450}} ->
                    ?_assertEqual(
                        {ExpectedKind, maps:get(target, Req), maps:get(request_id, Req),
                            maps:get(content, Req), 900002},
                        {
                            maps:get(kind, R),
                            maps:get(target, R),
                            maps:get(request_id, R),
                            maps:get(content, R),
                            maps:get(subject, Proof)
                        }
                    );
                Other ->
                    ?_assertEqual({expected_decode_ok, ExpectedKind}, {unexpected, Other})
            end
        end
     || {Req, ExpectedKind} <- Cases
    ].

journal_side_accepts_c2c_mutation_read_and_verify_test_() ->
    Id = <<"c2cmut:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>,
    L1 = msg_journal_transport_codec:request(
        <<"r-23">>, c2c_mutation_accepted_at, [Id, 350]
    ),
    {_, Op1, W1} = decode_request(L1),
    Ev = c2c_mutation_verify_event(),
    L2 = msg_journal_transport_codec:request(<<"r-24">>, verify_c2c_mutation, [Ev, 350]),
    {_, Op2, W2} = decode_request(L2),
    L3 = msg_journal_transport_codec:request(
        <<"r-25">>, c2c_projected_read_source_positions, [
            Ev#{request_time_ms => 1700000000050}, 350
        ]
    ),
    {_, Op3, W3} = decode_request(L3),
    RawPayload = maps:get(payload, Ev),
    [
        ?_assertEqual(
            {ok, {c2c_mutation_accepted_at, Id, 350}},
            imboy_journal_transport:decode_op(Op1, W1, 5000)
        ),
        ?_assertMatch(
            {ok, {verify_c2c_mutation, #{payload := PayloadDecoded}, 350}} when
                PayloadDecoded =:= RawPayload,
            imboy_journal_transport:decode_op(Op2, W2, 5000)
        ),
        ?_assertMatch(
            {ok, {c2c_projected_read_source_positions, #{request_time_ms := 1700000000050}, 350}},
            imboy_journal_transport:decode_op(Op3, W3, 5000)
        ),
        %% wire 上只有 payload_b64（纯 ASCII base64），不带原始 ETF payload
        ?_assertNot(maps:is_key(<<"payload">>, maps:get(<<"event">>, W2))),
        ?_assertEqual(
            base64:encode(maps:get(payload, Ev)),
            maps:get(<<"payload_b64">>, maps:get(<<"event">>, W2))
        )
    ].

c2c_action_client_requires_proof_test_() ->
    [
        ?_assertEqual(
            {error, invalid_lease_proof},
            msg_journal_transport_ops:append_c2c_action(
                undefined, c2c_action_local_event(), c2c_action_payload_map(), 100
            )
        ),
        ?_assertEqual(
            {error, invalid_lease_proof},
            msg_journal_transport_ops:append_c2c_mutation(
                1, c2c_mutation_edit_request(), undefined, 100
            )
        )
    ].

reply_restores_projected_read_source_positions_test_() ->
    Server = [<<"imboy_journal">>, <<"uirv1journal@127.0.0.1">>],
    Inner = [
        <<"ok">>,
        <<"c2c:900001:900002">>,
        [
            [<<"m-1">>, 11], [<<"m-2">>, <<"unavailable">>]
        ]
    ],
    Line = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-26\",\"result\":">>,
        json:encode([<<"ok">>, Inner, Server]),
        <<",\"result_unknown\":false}">>
    ]),
    ?_assertEqual(
        {<<"r-26">>,
            {ok, {ok, <<"c2c:900001:900002">>, [{<<"m-1">>, 11}, {<<"m-2">>, unavailable}]},
                {imboy_journal, 'uirv1journal@127.0.0.1'}}},
        msg_journal_transport_codec:decode(
            Line, fun(_) -> c2c_projected_read_source_positions end
        )
    ).

%% Journal jsonable 的非 UTF-8 标记对象在 read_partition_page 回包里还原为原始
%% ETF 二进制 payload，事件其余键经白名单还原为原子键（供 verify/投影直接使用）。
reply_restores_non_utf8_etf_payload_tag_test_() ->
    RawEtf = term_to_binary({read, [1, 2, 3], <<0, 131, 255>>}),
    EvWire = #{
        <<"event_id">> =>
            <<"c2cmut:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>,
        <<"idempotency_key">> =>
            <<"c2cmut:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>,
        <<"partition_key">> => <<"c2cmut:1000000091:1000000096">>,
        <<"partition_seq">> => 1,
        <<"schema_version">> => 1,
        <<"event_type">> => <<"message.c2c.mutation.v1">>,
        <<"producer_id">> => <<"1000000091">>,
        <<"payload">> => #{<<"$et_b64">> => base64:encode(RawEtf)},
        <<"accepted_at_ms">> => 1798163141043
    },
    Server = [<<"imboy_journal">>, <<"uirv1journal@127.0.0.1">>],
    Line = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-27\",\"result\":">>,
        json:encode([<<"ok">>, [<<"ok">>, [EvWire]], Server]),
        <<"}">>
    ]),
    {<<"r-27">>, {ok, {ok, [Ev]}, _}} =
        msg_journal_transport_codec:decode(Line, fun(_) -> read_partition_page end),
    [
        ?_assertEqual(RawEtf, maps:get(payload, Ev)),
        ?_assertEqual(1798163141043, maps:get(accepted_at_ms, Ev)),
        ?_assertEqual(1, maps:get(partition_seq, Ev))
    ].

non_tag_map_is_not_decoded_as_binary_test() ->
    %% 非单键 map（形似标记但含多余键）按普通 map 还原，不触发 base64 解码。
    Line =
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-28\",\"result\":[\"ok\",[\"ok\",{\"$et_b64\":\"YQ==\",\"extra\":1}],[\"imboy_journal\",\"uirv1journal@127.0.0.1\"]]}\n">>,
    {<<"r-28">>, {ok, {ok, M}, _}} =
        msg_journal_transport_codec:decode(Line, fun(_) -> get_event end),
    ?assertEqual(#{<<"$et_b64">> => <<"YQ==">>, <<"extra">> => 1}, M).

%% ===================================================================
%% A2: S2C 提醒族 + C2G action 窄传输契约互操作
%% ===================================================================

reminder_wire_args_roundtrip_through_journal_decode_test_() ->
    [
        ?_assertMatch(
            {ok, {due_recipient_hints, 64, 400}},
            decode_with_journal(due_recipient_hints, [64, 400])
        ),
        ?_assertMatch(
            {ok, {complete_recipient_hint, 1700000000000, <<"hint-1">>, 400}},
            decode_with_journal(complete_recipient_hint, [1700000000000, <<"hint-1">>, 400])
        ),
        ?_assertMatch(
            {ok,
                {append_recipient_at, <<"tn-a">>, 1000000091, <<"schedule-remind:7">>,
                    <<"{\"k\":1}">>, 1700000001000, 400}},
            decode_with_journal(append_recipient_at, [
                <<"tn-a">>, 1000000091, <<"schedule-remind:7">>, <<"{\"k\":1}">>, 1700000001000, 400
            ])
        ),
        ?_assertMatch(
            {ok,
                {scheduled_recipient_mutation, <<"tn-a">>, 1000000091, <<"s:1">>, hold, <<"tok-1">>,
                    400}},
            decode_with_journal(scheduled_recipient_mutation, [
                <<"tn-a">>, 1000000091, <<"s:1">>, hold, <<"tok-1">>, 400
            ])
        ),
        ?_assertMatch(
            {ok,
                {scheduled_recipient_mutation, <<"tn-a">>, 1000000091, <<"s:1">>, release,
                    <<"tok-1">>, 400}},
            decode_with_journal(scheduled_recipient_mutation, [
                <<"tn-a">>, 1000000091, <<"s:1">>, release, <<"tok-1">>, 400
            ])
        ),
        ?_assertMatch(
            {ok, {scheduled_recipient_holds, <<"tn-a">>, <<"cur-0">>, 64, 400}},
            decode_with_journal(scheduled_recipient_holds, [<<"tn-a">>, <<"cur-0">>, 64, 400])
        )
    ].

decode_with_journal(Op, Args) ->
    Line = msg_journal_transport_codec:request(<<"rq-1">>, Op, Args),
    {_, OpBin, WArgs} = decode_request(Line),
    imboy_journal_transport:decode_op(OpBin, WArgs, 5000).

%% The projected intent's publication probe is exactly two opaque ETF args
%% plus a timeout; settlement is three ETF args plus timeout. Keep the two
%% adjacent lifecycle operations distinct on the real Journal decoder.
enterprise_system_group_member_publication_wire_test() ->
    Intent = #{identity => #{operation_id => <<1:128>>, group_id => 19, epoch => 1}},
    Digest = crypto:hash(sha256, <<"owned projected member receipt">>),
    Token = <<"held-parent-token">>,
    Publish = enterprise_system_group_member_publication,
    Settle = settle_enterprise_system_group_member_receipt,
    Args = [Intent, Digest, 400],
    Line = msg_journal_transport_codec:request(<<"rq-1">>, Publish, Args),
    {_, OpBin, WArgs} = decode_request(Line),
    ?assertEqual(lists:sort([<<"arg1_b64">>, <<"arg2_b64">>, <<"timeout_ms">>]),
        lists:sort(maps:keys(WArgs))),
    ?assertEqual({ok, {Publish, Intent, Digest, 400}}, decode_with_journal(Publish, Args)),
    ?assertEqual({ok, {Settle, Intent, Digest, Token, 400}},
        decode_with_journal(Settle, [Intent, Digest, Token, 400])),
    ?assertEqual({error, <<"bad_request">>},
        decode_with_journal(Publish, [Intent, <<0:8>>, 400])),
    ?assertEqual({error, <<"bad_request">>},
        imboy_journal_transport:decode_op(OpBin, WArgs#{<<"arg3_b64">> => maps:get(<<"arg2_b64">>, WArgs)}, 5000)),
    ?assertEqual({ok, true, ?SERVER}, roundtrip_native(Publish, {ok, true, ?SERVER})),
    ?assertEqual({ok, false, ?SERVER}, roundtrip_native(Publish, {ok, false, ?SERVER})),
    ?assertEqual({ok, ok, ?SERVER}, roundtrip_native(Settle, {ok, ok, ?SERVER})).

c2g_action_wire_args_roundtrip_through_journal_decode_test_() ->
    Proof = session_proof(),
    ReadReq = #{
        id => <<"m1">>,
        kind => read,
        target => <<"te-1">>,
        target_msg_id => <<"m1">>,
        content => <<>>,
        window_ms => 0,
        member_version => 4,
        read_msg_ids => [<<"m0">>, <<"m1">>]
    },
    RevokeReq = #{
        id => <<"m2">>,
        kind => revoke,
        target => <<"te-2">>,
        target_msg_id => <<"m2">>,
        content => <<>>,
        window_ms => 120000
    },
    {ok, {append_group_action, 55, 3, R1, _, 400}} =
        decode_with_journal(append_group_action, [55, 3, ReadReq, Proof, 400]),
    {ok, {append_group_action, 55, 3, R2, _, 400}} =
        decode_with_journal(append_group_action, [55, 3, RevokeReq, Proof, 400]),
    [
        ?_assertEqual(ReadReq, R1),
        ?_assertEqual(RevokeReq, R2),
        ?_assertMatch(
            {ok, {group_member_status, 55, <<"tn-a">>, 3, 1000000091, 400}},
            decode_with_journal(group_member_status, [55, <<"tn-a">>, 3, 1000000091, 400])
        ),
        ?_assertMatch(
            {ok, {group_action_recipients, 55, 3, _, 400}},
            decode_with_journal(group_action_recipients, [55, 3, Proof, 400])
        )
    ].

server_reply_wire() ->
    [<<"imboy_journal">>, <<"uirv1journal@127.0.0.1">>].

reply_restores_due_recipient_hint_tuples_test() ->
    HintsWire = [
        [1700000000001, <<"h1">>, <<"tn-a">>, [<<"c2c_mutation">>, 11, 22]],
        [1700000000002, <<"h2">>, <<"tn-a">>, [<<"wal_group">>, [101, 102]]],
        [1700000000003, <<"h3">>, <<"tn-a">>, [<<"group_terminal">>, 103]],
        [1700000000004, <<"h4">>, <<"tn-a">>, [<<"wal_recipient">>, 104]],
        [1700000000005, <<"h5">>, <<"tn-a">>, 105]
    ],
    Line = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-h1\",\"result\":">>,
        json:encode([<<"ok">>, [<<"ok">>, HintsWire], server_reply_wire()]),
        <<"}">>
    ]),
    {_, {ok, {ok, Hints}, _}} =
        msg_journal_transport_codec:decode(Line, fun(_) -> due_recipient_hints end),
    Expected = [
        {1700000000001, <<"h1">>, <<"tn-a">>, {c2c_mutation, 11, 22}},
        {1700000000002, <<"h2">>, <<"tn-a">>, {wal_group, [101, 102]}},
        {1700000000003, <<"h3">>, <<"tn-a">>, {group_terminal, 103}},
        {1700000000004, <<"h4">>, <<"tn-a">>, {wal_recipient, 104}},
        {1700000000005, <<"h5">>, <<"tn-a">>, 105}
    ],
    ?assertEqual(Expected, Hints).

reply_restores_scheduled_holds_and_member_status_test_() ->
    HoldsWire = [[<<"hid1">>, [1000000091, <<"schedule-remind:7">>, <<"tok">>, 1700000000000]]],
    Line1 = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-h2\",\"result\":">>,
        json:encode([<<"ok">>, [<<"ok">>, HoldsWire, <<"hid1">>], server_reply_wire()]),
        <<"}">>
    ]),
    {_, R1} = msg_journal_transport_codec:decode(Line1, fun(_) -> scheduled_recipient_holds end),
    Line2 = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"r-h3\",\"result\":">>,
        json:encode([<<"ok">>, [<<"ok">>, <<"active">>, 4], server_reply_wire()]),
        <<"}">>
    ]),
    {_, R2} = msg_journal_transport_codec:decode(Line2, fun(_) -> group_member_status end),
    [
        ?_assertMatch(
            {ok,
                {ok,
                    [{<<"hid1">>, {1000000091, <<"schedule-remind:7">>, <<"tok">>, 1700000000000}}],
                    <<"hid1">>},
                _},
            R1
        ),
        ?_assertMatch({ok, {ok, active, 4}, _}, R2)
    ].

verify_recipient_wire_args_preserve_not_before_ms_test_() ->
    E8 = #{
        event_id => <<"s2cnotice:AB">>,
        idempotency_key => <<"s2cnotice:AB">>,
        partition_key => <<"s2cnotice:92">>,
        partition_seq => 1,
        schema_version => 1,
        event_type => <<"delivery.recipient.v1">>,
        payload => <<"{\"from_id\":900001}">>,
        not_before_ms => 1700000001000
    },
    E7 = maps:without([not_before_ms], E8),
    [
        ?_assertEqual(
            {ok, {verify_recipient, E8, 500}},
            decode_with_journal(verify_recipient, [E8, 500])
        ),
        ?_assertEqual(
            {ok, {verify_recipient, E7, 500}},
            decode_with_journal(verify_recipient, [E7, 500])
        )
    ].

set_lease_fence_wire_and_local_guard_test_() ->
    Keys = [
        {user, <<"tn-a">>, 51},
        {device, <<"tn-a">>, 51, <<"dev-1">>},
        {session, <<"tn-a">>, 51, <<"sess-1">>},
        {relation, <<"tn-a">>, 51, 56}
    ],
    Decoded = [decode_with_journal(set_lease_fence, [K, 3, revoked, 500]) || K <- Keys],
    [
        ?_assertEqual(
            [{ok, {set_lease_fence, K, 3, revoked, 500}} || K <- Keys],
            Decoded
        ),
        %% 本地守卫不发 wire：非法 key/status/timeout 返回 facade 同一错误
        ?_assertEqual(
            {error, invalid_lease_fence},
            msg_journal_transport_ops:set_lease_fence(
                {relation, <<"tn-a">>, 51, 51}, 3, revoked, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_lease_fence},
            msg_journal_transport_ops:set_lease_fence(
                {user, <<"tn-a">>, 51}, 3, bad_status, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_timeout},
            msg_journal_transport_ops:set_lease_fence(
                {user, <<"tn-a">>, 51}, 3, revoked, 0
            )
        ),
        ?_assertEqual(
            {error, invalid_partition_key},
            msg_journal_transport_ops:partition_owner(
                <<>>, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_timeout},
            msg_journal_transport_ops:partition_owner(
                <<"c2g:880001">>, 0
            )
        ),
        ?_assertEqual(
            {error, invalid_timeout},
            msg_journal_transport_ops:expiring_grant(
                <<"tn-a">>, {read, <<"k1">>}, -1
            )
        )
    ].

partition_owner_roundtrip_test_() ->
    {ok, _} = decode_with_journal(partition_owner, [<<"c2g:880001">>, 500]),
    Server = {imboy_journal, node()},
    Natives = [
        {ok, {ok, unowned}, Server},
        {ok, {ok, {active, 3}}, Server},
        {ok, {ok, {retired, 7}}, Server},
        {ok, {error, invalid_partition_key}, Server},
        {error, invalid_partition_key}
    ],
    [?_assertEqual(N, roundtrip_native(partition_owner, N)) || N <- Natives].

expiring_grant_wire_and_roundtrip_test_() ->
    RawBin = <<0, 255, 131, 13, 10, 1>>,
    PutOp = {put, <<"bot-direct:99">>, {grant, 1800000000000, RawBin}, 1800000060000, RawBin},
    {ok, {expiring_grant, <<"tn-a">>, DecodedPut, 500}} =
        decode_with_journal(expiring_grant, [<<"tn-a">>, PutOp, 500]),
    {ok, {expiring_grant, <<"tn-a">>, {read, <<"bot-direct:99">>}, 500}} =
        decode_with_journal(expiring_grant, [<<"tn-a">>, {read, <<"bot-direct:99">>}, 500]),
    Server = {imboy_journal, node()},
    Natives = [
        {ok, missing, Server},
        {ok, {grant, 1800000000000, RawBin}, Server},
        {ok, ok, Server},
        {ok, {error, invalid_expiring_grant}, Server},
        {error, invalid_timeout}
    ],
    [
        ?_assertEqual(PutOp, DecodedPut),
        ?_assertEqual(Natives, [roundtrip_native(expiring_grant, N) || N <- Natives])
    ].

lines_within_limit_test_() ->
    [
        ?_assert(msg_journal_transport_client:lines_within_limit([<<"abc">>], <<>>, 4)),
        ?_assert(msg_journal_transport_client:lines_within_limit([<<"abcd">>], <<>>, 4)),
        ?_assertNot(msg_journal_transport_client:lines_within_limit([<<"abcde">>], <<>>, 4)),
        ?_assertNot(msg_journal_transport_client:lines_within_limit([], <<"abcde">>, 4)),
        ?_assert(msg_journal_transport_client:lines_within_limit([], <<"abcd">>, 4))
    ].

roundtrip_native(Op, Native) ->
    %% 定向（MODS 子集）运行下 deps 模块可能尚未加载；显式装载保证本套件
    %% 自足（全量运行下为 no-op）。
    {module, _} = code:ensure_loaded(imboy_journal_transport),
    J = imboy_journal_transport:jsonable(Native),
    Line = iolist_to_binary([
        <<"{\"ok\":true,\"v\":1,\"req\":\"rt-1\",\"result\":">>,
        json:encode(J),
        <<"}">>
    ]),
    {_, R} = msg_journal_transport_codec:decode(Line, fun(_) -> Op end),
    R.

%% ===================================================================
%% window 9: $etf_b64 envelope + 8 new ops wire_args / local guards
%% ===================================================================

window9_wire_args_journal_decode_test_() ->
    Proof = session_proof(),
    Event = #{
        event_id => <<"c2g:4:1">>,
        idempotency_key => <<"c2g:4:1">>,
        partition_key => <<"c2g:4">>,
        event_type => <<"message.c2g.accepted">>,
        producer_id => <<"51">>,
        schema_version => 1,
        accepted_at_ms => 1700000000000,
        payload => <<0, 255, 131, 7>>,
        recipient_uids => [51, 56]
    },
    Target = #{
        partition_key => <<"c2g:4">>,
        partition_seq => 9,
        event_id => <<"c2g:4:1">>,
        payload => <<255, 0>>
    },
    {ok, {group_send_context, 60, 9, P1, 300}} =
        decode_with_journal(group_send_context, [60, 9, Proof, 300]),
    {ok, {append_group_with_sequence, Ev2, 60, 9, 3, _P2, 300}} =
        decode_with_journal(append_group_with_sequence, [Event, 60, 9, 3, Proof, 300]),
    {ok, {group_member_status_batch, <<"tn-1">>, 51, [{60, 9}, {61, 10}], 300}} =
        decode_with_journal(group_member_status_batch, [<<"tn-1">>, 51, [{60, 9}, {61, 10}], 300]),
    {ok, {append_group_device_ack, 60, 9, T2, _P3, 300}} =
        decode_with_journal(append_group_device_ack, [60, 9, Target, Proof, 300]),
    {ok, {append_s2c_device_ack, <<"s2cnotice:abc">>, _P4, 300}} =
        decode_with_journal(append_s2c_device_ack, [<<"s2cnotice:abc">>, Proof, 300]),
    VerifyAck = #{
        event_id => <<"a1">>,
        idempotency_key => <<"a1">>,
        partition_key => <<"s2c:1">>,
        partition_seq => 2
    },
    {ok, {verify_s2c_device_ack, VA2, 300}} =
        decode_with_journal(verify_s2c_device_ack, [VerifyAck, 300]),
    {ok, {append_s2c_delete, <<"C2C_DEL_EVERYONE">>, 56, <<"msg-9">>, 4, P5, 300}} =
        decode_with_journal(append_s2c_delete, [
            <<"C2C_DEL_EVERYONE">>, 56, <<"msg-9">>, 4, c2c_proof(), 300
        ]),
    {ok, {append_s2c_delete, <<"C2G_DEL_FOR_ME">>, 60, <<"msg-10">>, 4, P6, 300}} =
        decode_with_journal(append_s2c_delete, [
            <<"C2G_DEL_FOR_ME">>, 60, <<"msg-10">>, 4, session_proof(), 300
        ]),
    {ok, {verify_s2c_delete, VD2, 300}} =
        decode_with_journal(verify_s2c_delete, [VerifyAck, 300]),
    [
        ?_assert(is_map(P1) andalso maps:get(aud, P1) =:= session),
        ?_assertEqual(Event, Ev2),
        ?_assertEqual(Target, T2),
        ?_assertEqual(VerifyAck, VA2),
        ?_assertEqual(VerifyAck, VD2),
        ?_assert(is_map(P5) andalso maps:get(aud, P5) =:= c2c_send),
        ?_assert(is_map(P6) andalso maps:get(aud, P6) =:= session)
    ].

etf_reply_line(_Op, Term) ->
    Result = #{<<"$etf_b64">> => base64:encode(term_to_binary(Term, [deterministic]))},
    iolist_to_binary(json:encode(#{v => 1, req => <<"w9-etf">>, ok => true, result => Result})).

window9_etf_reply_roundtrip_test_() ->
    Server = {imboy_journal, node()},
    Ops = [
        group_send_context,
        append_group_with_sequence,
        group_member_status_batch,
        append_group_device_ack,
        append_s2c_device_ack,
        verify_s2c_device_ack,
        append_s2c_delete,
        verify_s2c_delete
    ],
    Terms = [
        {ok, {ok, #{member_version => 3, recipient_uids => [51, 56], tags => {a, 1}}}, Server},
        {ok, {ok, committed, <<"id-1">>, <<"c2g:60">>, 12, 34}, Server},
        {ok, {ok, true}, Server},
        {ok, {ok, duplicate, <<"rcpt-1">>, <<"c2g:60">>, 11}, Server},
        {ok, {ok, committed, <<"rcpt-2">>, <<"s2cnotice">>, 5}, Server},
        {ok, ok, Server},
        {ok, {ok, committed, <<"ev-del">>, <<"s2cdel:9">>, 8}, Server},
        {ok, ok, Server}
    ],
    [
        begin
            Line = etf_reply_line(Op, N),
            {<<"w9-etf">>, R} = msg_journal_transport_codec:decode(Line, fun(_) -> Op end),
            ?_assertEqual(N, R)
        end
     || {Op, N} <- lists:zip(Ops, Terms)
    ].

window9_etf_malformed_safe_test() ->
    Bad1 = msg_journal_transport_codec:decode(
        <<"{\"v\":1,\"req\":\"b1\",\"ok\":true,\"result\":{\"$etf_b64\":\"!!!not-b64\"}}">>,
        fun(_) -> append_s2c_delete end
    ),
    BadBin = base64:encode(<<1, 2, 3, 4, 5>>),
    Line2 = iolist_to_binary([
        <<"{\"v\":1,\"req\":\"b2\",\"ok\":true,\"result\":{\"$etf_b64\":\"">>, BadBin, <<"\"}}">>
    ]),
    Bad2 = msg_journal_transport_codec:decode(Line2, fun(_) -> append_s2c_delete end),
    ?assertMatch({<<"b1">>, _}, Bad1),
    ?assertMatch({<<"b2">>, _}, Bad2).

window9_client_local_guards_test_() ->
    [
        ?_assertEqual(
            {error, invalid_lease_proof},
            msg_journal_transport_ops:group_send_context(60, 9, bad_proof, 500)
        ),
        ?_assertEqual(
            {error, invalid_group_member_batch},
            msg_journal_transport_ops:group_member_status_batch(<<"tn">>, 51, [], 500)
        ),
        ?_assertEqual(
            {error, invalid_lease_proof},
            msg_journal_transport_ops:append_group_device_ack(60, 9, #{}, bad_proof, 500)
        ),
        ?_assertEqual(
            {error, invalid_lease_proof},
            msg_journal_transport_ops:append_s2c_device_ack(<<"s2cnotice:x">>, bad_proof, 500)
        ),
        ?_assertEqual(
            {error, invalid_s2c_device_ack},
            msg_journal_transport_ops:verify_s2c_device_ack(<<"not-map">>, 500)
        ),
        ?_assertEqual(
            {error, invalid_s2c_delete},
            msg_journal_transport_ops:verify_s2c_delete(<<"not-map">>, 500)
        ),
        ?_assertEqual(
            {error, invalid_s2c_delete},
            msg_journal_transport_ops:append_s2c_delete(
                <<"BAD_ACTION">>, 56, <<"t">>, 9, #{}, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_s2c_delete},
            msg_journal_transport_ops:append_s2c_delete(
                <<"C2C_DEL_EVERYONE">>, 56, binary:copy(<<"t">>, 41), 9, #{}, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_timeout},
            msg_journal_transport_ops:append_s2c_delete(
                <<"C2C_DEL_EVERYONE">>, 56, <<"t">>, 9, #{}, 0
            )
        )
    ].

%% ===================================================================
%% window 10: fenced chain + channel_audience + progress wire roundtrip
%% ===================================================================

window10_wire_args_journal_decode_test_() ->
    Proof = session_proof(),
    RawBin = <<0, 255, 131, 4, 5>>,
    FReq = #{
        scope => <<"channel:42">>,
        request_id => <<"w10-rq-1">>,
        payload => RawBin,
        expected_revisions => #{owner => {1, <<"r">>}},
        receipt => #{request_sha256 => RawBin, value => <<1, 2, 3>>}
    },
    {ok, {append_fenced_event, FR2, _P1, 500}} =
        decode_with_journal(append_fenced_event, [FReq, Proof, 500]),
    {ok, {fenced_event_receipt, RR2, _P2, 500}} =
        decode_with_journal(fenced_event_receipt, [FReq, Proof, 500]),
    Ev = #{
        event_id => <<"fenced-event:9">>,
        idempotency_key => <<"fenced-event:9">>,
        partition_key => <<"fenced:x">>,
        partition_seq => 2,
        accepted_at_ms => 1700000000000,
        payload => RawBin
    },
    {ok, {verify_fenced_event, Ev2, 500}} =
        decode_with_journal(verify_fenced_event, [Ev, 500]),
    CAOp = {put, 42, 3, [#{<<"uid">> => 51}]},
    {ok, {channel_audience, <<"tn-1">>, CAOp2, 500}} =
        decode_with_journal(channel_audience, [<<"tn-1">>, CAOp, 500]),
    Part = <<"fenced:", (binary:copy(<<"a">>, 64))/binary>>,
    {ok, {fenced_partition_progress, <<"postgres-projector-v1">>, Part2, 500}} =
        decode_with_journal(fenced_partition_progress, [<<"postgres-projector-v1">>, Part, 500]),
    [
        ?_assertEqual(FReq, FR2),
        ?_assertEqual(FReq, RR2),
        ?_assertEqual(Ev, Ev2),
        ?_assertEqual(CAOp, CAOp2),
        ?_assertEqual(Part, Part2)
    ].

window10_etf_reply_shapes_test_() ->
    Server = {imboy_journal, node()},
    Cases = [
        {append_fenced_event,
            {ok, {ok, committed, <<"fenced-event:1">>, <<"fenced:aa">>, 5}, Server}},
        {fenced_event_receipt, {ok, {ok, #{receipt => {7, <<"v">>}}}, Server}},
        {verify_fenced_event, {ok, ok, Server}},
        {channel_audience, {ok, {ok, {<<"k">>, 3, <<"d">>}, [#{<<"uid">> => 51}]}, Server}},
        {channel_audience, {ok, missing, Server}},
        {fenced_partition_progress, {ok, #{head => 4, checkpoint => 4}, Server}}
    ],
    [
        begin
            Line = iolist_to_binary(
                json:encode(#{
                    v => 1,
                    req => <<"w10-rt">>,
                    ok => true,
                    result => #{
                        <<"$etf_b64">> => base64:encode(term_to_binary(Term, [deterministic]))
                    }
                })
            ),
            {_, R} = msg_journal_transport_codec:decode(Line, fun(_) -> Op end),
            ?_assertEqual(Term, R)
        end
     || {Op, Term} <- Cases
    ].

window10_client_local_guards_test_() ->
    Part = <<"fenced:", (binary:copy(<<"a">>, 64))/binary>>,
    [
        ?_assertEqual(
            {error, invalid_idempotency_profile},
            msg_journal_transport_ops:append_fenced_event(
                #{scope => <<"cs-conversation:x">>}, bad_proof, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_lease_proof},
            msg_journal_transport_ops:fenced_event_receipt(
                #{scope => <<"channel:1">>}, bad_proof, 500
            )
        ),
        ?_assertEqual(
            {error, invalid_fenced_event},
            msg_journal_transport_ops:verify_fenced_event(<<"not-map">>, 500)
        ),
        ?_assertEqual(
            {error, invalid_channel_audience},
            msg_journal_transport_ops:channel_audience(not_bin, {read, 1}, 500)
        ),
        ?_assertEqual(
            {error, invalid_fenced_partition_progress_request},
            msg_journal_transport_ops:fenced_partition_progress(<<"c">>, <<"fenced:short">>, 500)
        ),
        ?_assert(
            msg_journal_transport_ops:fenced_partition_progress(<<"c">>, Part, 0) =:=
                {error, invalid_fenced_partition_progress_request}
        )
    ].

window11_all_wire_args_journal_decode_and_exports_test() ->
    Cases = [
        {activate_group_baseline, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            250
        ]},
        {activate_parent_group_baseline, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            250
        ]},
        {admit_channel_group_member, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            {read, 7},
            250
        ]},
        {append, [#{status => <<0, 159, 255>>, mode => active}, 250]},
        {append_authorized_group_mute, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {append_cs_device_ack, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {append_cs_widget_event, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {append_enterprise_c2c, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {append_enterprise_channel, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {append_enterprise_group, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            250
        ]},
        {append_group_alias, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            250
        ]},
        {append_group_mute, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {append_group_role_change, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {append_rtc_signal, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {c2c_mutation_replay_refs, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {c2c_read_source_positions, [#{status => <<0, 159, 255>>, mode => active}, 250]},
        {check_group_action_replay, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {check_group_alias_notice, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            {read, 7},
            250
        ]},
        {check_group_mute_notice, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            {read, 7},
            250
        ]},
        {check_group_parent_authority, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {check_group_replay_tenure, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {check_group_role_notice, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {check_rtc_delivery_leases, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {check_rtc_sender_at_head, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {check_rtc_sibling_leases, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {check_s2c_group_recipient, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {claim_external_enterprise_receipt, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {cs_conversation_replay, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {cs_conversation_response, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {cs_legacy_reservation, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {cs_widget_receipt, [#{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250]},
        {cs_widget_replay, [#{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250]},
        {cs_widget_response, [#{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250]},
        {dissolve_group, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {enable_group_encryption, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {enterprise_group_send_context, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {enterprise_nonce_cutover, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {enterprise_receipt_cutover, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {group_action_replay_ranges, [#{status => <<0, 159, 255>>, mode => active}, 250]},
        {group_alias_member_context, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {group_parent_departure_ready, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {group_parent_departure_snapshot, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            250
        ]},
        {group_rejoin_context, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {group_replay_ranges, [#{status => <<0, 159, 255>>, mode => active}, 250]},
        {group_role_receipt, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {hold_group_parent_authority, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            250
        ]},
        {leave_group, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {remove_group_member, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {parent_group_moderation_roles_ready, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            250
        ]},
        {peer_leave_status, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            {read, 7},
            250
        ]},
        {personal_group_scope_ready, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {publish_enterprise_resource, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250
        ]},
        {publish_group_parent_authority, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            250
        ]},
        {read_rtc_call, [#{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250]},
        {record_personal_group_scope, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {rejoin_group, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            {read, 7},
            <<"eight">>,
            250
        ]},
        {reserve_enterprise_nonce, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {revision_fence, [#{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, 250]},
        {revoke_group_parent_member, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            <<"six">>,
            {read, 7},
            250
        ]},
        {s2c_group_recipient_status, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            250
        ]},
        {s2c_replay_refs, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {set_group_member, [
            #{status => <<0, 159, 255>>, mode => active},
            {ok, <<"two-v">>},
            [1, 2, <<"tri">>],
            <<"four">>,
            5,
            250
        ]},
        {settle_external_enterprise_receipt, [
            #{status => <<0, 159, 255>>, mode => active}, {ok, <<"two-v">>}, [1, 2, <<"tri">>], 250
        ]},
        {supports_personal_group_activation, [250]},
        {supports_workspace_group_activation, [250]},
        {c2g_attachment_write_ready, [250]},
        {c2g_attachment_reader_identity, [250]},
        {bind_group_moderation_roles, [<<"t">>, 19, 1, #{101 => {1, 5}, 102 => {1, 1}}, 250]},
        {bind_parent_group_moderation_roles, [<<"t">>, 19, 1, #{101 => {1, 5}, 102 => {1, 1}}, 250]},
        {supports_channel_admission, [250]},
        {supports_read_only_group_parent, [250]},
        {verify_cs_device_ack, [#{status => <<0, 159, 255>>, mode => active}, 250]}
    ],
    ?assertEqual(72, length(Cases)),
    lists:foreach(
        fun({Op, Args}) ->
            Timeout = lists:last(Args),
            Expected = list_to_tuple([Op | lists:sublist(Args, length(Args) - 1) ++ [Timeout]]),
            ?assertEqual({ok, Expected}, decode_with_journal(Op, Args)),
            {module, _} = code:ensure_loaded(msg_journal_transport_client),
            %% r26 分域拆族后，route 侧白名单完整性=每个 wire op 恰好被一个
            %% msg_journal_route_* 族模块导出（不依赖族归属的硬编码清单，
            %% 双重导出/漏导出都当场红）。
            Owners = [
                F
             || F <- route_family_modules(),
                begin
                    {module, _} = code:ensure_loaded(F),
                    erlang:function_exported(F, Op, length(Args))
                end
            ],
            ?assertEqual(1, length(Owners)),
            %% client 侧完整性=op_class 对每个 wire op 已知（未知 op 由
            %% op_class 显式崩溃，fail-loud 语义与拆族前 undef 一致）。
            ?assert(class_known(Op)),
            {module, imboy_journal} = code:ensure_loaded(imboy_journal),
            ?assert(erlang:function_exported(imboy_journal, Op, length(Args))),
            BadArgs = lists:droplast(Args) ++ [0],
            ?assertEqual(
                {error, invalid_timeout}, msg_journal_transport_client:call_op(Op, BadArgs)
            ),
            ?assertEqual(
                {error, invalid_operation}, msg_journal_route_dispatch:dispatch(Op, tl(Args))
            ),
            ?assert(erlang:function_exported(msg_journal_transport_client, call_op, 2))
        end,
        Cases
    ),
    %% Local timeout guard on client does not reach network
    ?assertEqual({error, invalid_timeout}, msg_journal_transport_client:call_op(append, [#{}, 0])),
    ?assertEqual(
        {error, invalid_timeout},
        msg_journal_transport_client:call_op(revision_fence, [<<"t">>, {read, <<"k">>}, -1])
    ),
    ok.

%% msg_journal_route_* 族模块清单（window11 白名单覆盖面检查用）。
route_family_modules() ->
    [
        msg_journal_route_c2c,
        msg_journal_route_cs,
        msg_journal_route_enterprise,
        msg_journal_route_group_read,
        msg_journal_route_group_write,
        msg_journal_route_lease,
        msg_journal_route_ops,
        msg_journal_route_recipient,
        msg_journal_route_rtc,
        msg_journal_route_s2c
    ].

%% Only registered operations have a known transport class.
class_known(Op) ->
    Class = msg_journal_transport_client:op_class(Op),
    lists:member(Class, [special, call, guarded_call]).

remote_default_deadlines_test_() ->
    pure_mock_fixture:isolated(fun() ->
        persistent_term:put({msg_journal_route, mode}, remote),
        Server = spawn_link(fun echo_requests/0),
        true = register(msg_journal_transport_client, Server),
        try
            ?assertEqual({health, [], 5000}, msg_journal_route_ops:health()),
            ?assertEqual({overview, [], 5000}, msg_journal_route_ops:overview()),
            ?assertEqual({list_partitions, [], 5000}, msg_journal_route_ops:list_partitions()),
            ?assertEqual(
                {checkpoint_position, [<<"consumer">>, <<"partition">>], 5000},
                msg_journal_route_lease:checkpoint_position(<<"consumer">>, <<"partition">>)
            ),
            ?assertEqual(
                {get_event, [<<"key">>, 250], 250}, msg_journal_route_ops:get_event(<<"key">>, 250)
            ),
            ?assertEqual(
                {error, invalid_operation},
                msg_journal_transport_client:call_op(unknown_operation, [250])
            ),
            ?assertEqual(
                {error, invalid_operation}, msg_journal_route_dispatch:dispatch(health, [250])
            )
        after
            Server ! stop
        end
    end).

echo_requests() ->
    receive
        {'$gen_call', From, {call, Op, Args, Wait}} ->
            gen_server:reply(From, {Op, Args, Wait}),
            echo_requests();
        stop ->
            ok
    end.

personal_group_activation_remote_codec_test() ->
    Bind = bind_group_moderation_roles,
    Supports = supports_personal_group_activation,
    Roles = #{101 => {1, 5}, 102 => {1, 3}},
    Args = [<<"t">>, 19, 1, Roles, 250],
    ?assertEqual(
        {ok, {bind_group_moderation_roles, <<"t">>, 19, 1, Roles, 250}},
        decode_with_journal(Bind, Args)
    ),
    ?assertEqual(
        {ok, {supports_personal_group_activation, 250}},
        decode_with_journal(Supports, [250])
    ),
    ?assertEqual(
        {error, <<"bad_request">>},
        decode_with_journal(Bind, [<<"t">>, 19, 1, #{101 => {1, 5}, 102 => bad}, 250])
    ),
    %% An old protocol-v1 peer cannot acknowledge the new operation.
    OldReply = iolist_to_binary(
        json:encode(#{
            v => 1,
            req => <<"rq-1">>,
            ok => false,
            error => <<"unknown_op">>,
            result_unknown => false
        })
    ),
    ?assertEqual({error, unknown_op}, msg_journal_transport_codec:reply(Supports, OldReply)),
    ?assertEqual({error, unknown_op}, msg_journal_transport_codec:reply(Bind, OldReply)),
    ?assertEqual({error, invalid_timeout}, msg_journal_transport_client:call_op(Supports, [0])),
    ?assertEqual(
        {error, invalid_timeout},
        msg_journal_transport_client:call_op(
            Bind,
            [<<"t">>, 19, 1, Roles, 0]
        )
    ).

workspace_group_activation_remote_codec_test() ->
    Bind = bind_parent_group_moderation_roles,
    Supports = supports_workspace_group_activation,
    Roles = #{101 => {1, 5}, 102 => {1, 3}},
    Args = [<<"t">>, 19, 1, Roles, 250],
    ?assertEqual(
        {ok, {bind_parent_group_moderation_roles, <<"t">>, 19, 1, Roles, 250}},
        decode_with_journal(Bind, Args)
    ),
    ?assertEqual(
        {ok, {supports_workspace_group_activation, 250}},
        decode_with_journal(Supports, [250])
    ),
    ?assertEqual(
        {error, <<"bad_request">>},
        decode_with_journal(Bind, [<<"t">>, 19, 1, #{101 => {1, 5}, 102 => bad}, 250])
    ),
    OldReply = iolist_to_binary(json:encode(#{v => 1, req => <<"rq-1">>,
        ok => false, error => <<"unknown_op">>, result_unknown => false})),
    Denied = iolist_to_binary(json:encode(#{v => 1, req => <<"rq-1">>,
        ok => false, error => <<"forbidden_for_role">>, result_unknown => false})),
    ?assertEqual({error, unknown_op}, msg_journal_transport_codec:reply(Supports, OldReply)),
    ?assertEqual({error, unknown_op}, msg_journal_transport_codec:reply(Bind, OldReply)),
    ?assertEqual({error, forbidden_for_role}, msg_journal_transport_codec:reply(Supports, Denied)),
    ?assertEqual({error, invalid_timeout}, msg_journal_transport_client:call_op(Supports, [0])),
    ?assertEqual({error, invalid_timeout}, msg_journal_transport_client:call_op(
        Bind, [<<"t">>, 19, 1, Roles, 0])).

organization_revision_append_wire_test() ->
    Op = append_if_owner_and_revisions,
    E = (c2c_event())#{revision_preconditions_required => true},
    R = [
        {<<"organization-member:99:1">>, 1, <<"owner">>},
        {<<"organization-member:99:2">>, 2, <<"member">>}
    ],
    Args = [E, 3, c2c_proof(), R, 900],
    ?assertEqual(
        {ok, {append_owned_c2c_with_revisions, E, 3, wire_c2c_proof(), R, 900}},
        decode_with_journal(Op, Args)
    ),
    ?assertEqual({error, <<"bad_request">>}, decode_with_journal(Op, [E, 3, c2c_proof(), [], 900])),
    ?assertEqual(
        {error, <<"bad_request">>},
        decode_with_journal(Op, [E, 3, c2c_proof(), [hd(R), hd(R)], 900])
    ),
    ?assertEqual(
        {error, revision_precondition_required},
        msg_journal_route_lease:append_if_owner_and_lease(E, 3, c2c_proof(), 900)
    ),
    ?assertError(
        revision_precondition_required,
        msg_journal_transport_codec:wire_args(append_if_owner_and_lease, [E, 3, c2c_proof(), 900])
    ),
    ?assertEqual(
        {error, invalid_timeout},
        msg_journal_transport_client:call_op(Op, [E, 3, c2c_proof(), R, 0])
    ),
    OldReply = iolist_to_binary(
        json:encode(#{
            v => 1,
            req => <<"rq-1">>,
            ok => false,
            error => <<"unknown_op">>,
            result_unknown => false
        })
    ),
    ?assertEqual({error, unknown_op}, msg_journal_transport_codec:reply(Op, OldReply)),
    ?assert(erlang:function_exported(msg_journal_route_lease, Op, 5)),
    Digest = crypto:hash(sha256, <<"opaque org revision expected set">>),
    Stored = E#{revision_precondition_digest => Digest, partition_seq => 1},
    Native = {ok, {ok, Stored}, {imboy_journal, 'journal@127.0.0.1'}},
    ?assertEqual(Native, roundtrip_native(get_event, Native)).
