-module(msg_journal_c2c_delivery).
-moduledoc """
Immediate online notification after an authorized ordinary C2C commit.
Only the producer's new receipt starts a delivery attempt. Read the immutable
event back from the WAL before routing. A route attempt is neither a device
receipt nor a durable consumer checkpoint.
""".

%% route_committed/3 是白盒入口：WAL 读回后的 decode 三形态门 + 信封授权
%% 复核只有本入口可直达（EUnit 形态脸直调；生产链路仍只走 after_append）。
-export([
    after_enterprise_append/2,
    after_append/3,
    authorized_recipient/4,
    notify/4,
    route_committed/3,
    replay_envelope/3,
    replay_read_source/5
]).

-define(ORG_DIRECT, <<"organization_direct">>).

%% Event is the canonical event submitted by the trusted producer. Mapping is
%% the active mapping used for this acceptance, never a value from the client.
after_append({ok, duplicate, _Partition, _Seq}, _Event, _Mapping) ->
    skipped;
after_append(
    {ok, new, Partition, Seq},
    #{event_id := EventId, partition_key := Partition} = Event,
    #{
        <<"partition_key">> := Partition,
        <<"cutover_epoch">> := Epoch,
        <<"journal_start_seq">> := JStart,
        <<"conv_start_seq">> := CStart
    }
) when
    is_integer(Epoch), Epoch > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case msg_journal_c2c_sequence:map(Seq, JStart, CStart) of
                {ok, ConvSeq} ->
                    try
                        read_and_route(Tenant, EventId, Event, Seq, ConvSeq)
                    catch
                        Class:Reason ->
                            logger:warning("Journal C2C delivery failed: ~p:~p", [Class, Reason]),
                            {error, journal_delivery_unavailable}
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, invalid_delivery_tenant}
    end;
after_append({ok, new, _, _}, _Event, _Mapping) ->
    {error, invalid_delivery_mapping};
after_append(_Unconfirmed, _Event, _Mapping) ->
    skipped.

-spec after_enterprise_append(binary(), {binary(), binary(), pos_integer()}) -> term().
after_enterprise_append(Tenant, {Id, Partition, Seq}) ->
    case msg_journal_route_lease:partition_cutover(Partition, timeout()) of
        {ok, {ok, #{tenant := Tenant, journal_start_seq := Start, conv_start_seq := Base}}, _} ->
            case msg_journal_c2c_sequence:map(Seq, Start, Base) of
                {ok, ConvSeq} ->
                    case msg_journal_route_ops:get_event(Id, timeout()) of
                        {ok,
                            {ok,
                                #{
                                    event_id := Id,
                                    partition_key := Partition,
                                    partition_seq := Seq,
                                    event_type := <<"message.c2c.accepted">>,
                                    enterprise_admitted := true
                                } = Stored},
                            _} ->
                            route_committed(Tenant, Stored, ConvSeq);
                        _ ->
                            {error, committed_delivery_unavailable}
                    end;
                Error ->
                    Error
            end;
        _ ->
            {error, invalid_delivery_mapping}
    end.

read_and_route(Tenant, EventId, Event, Seq, ConvSeq) ->
    Expected = Event#{event_type => <<"message.c2c.accepted">>, partition_seq => Seq},
    case msg_journal_route_ops:get_event(EventId, timeout()) of
        {ok, {ok, Stored}, _Leader} when Stored =:= Expected ->
            route_committed(Tenant, Stored, ConvSeq);
        {ok, {ok, _Other}, _Leader} ->
            {error, committed_delivery_mismatch};
        {ok, {error, Reason}, _Leader} ->
            {error, {committed_delivery_unavailable, Reason}};
        _ ->
            {error, committed_delivery_unavailable}
    end.

route_committed(Tenant, Event, ConvSeq) ->
    deliver_committed({online, Tenant}, Event, ConvSeq).

-spec replay_envelope(pos_integer(), map(), pos_integer()) ->
    {ok, map()} | expired | {error, atom()}.
replay_envelope(Uid, Event, ConvSeq) ->
    deliver_committed({offline, Uid}, Event, ConvSeq).

%% Only the sender named by an already verified read event can use this path.
%% The ordinary recipient replay and receipt routes are unchanged.
-spec replay_read_source(pos_integer(), pos_integer(), binary(), map(), pos_integer()) ->
    {ok, map()} | expired | {error, atom()}.
replay_read_source(Sender, Reader, MsgId, Event, ConvSeq) ->
    deliver_committed({read_source, Sender, Reader, MsgId}, Event, ConvSeq).

deliver_committed(
    Destination,
    #{
        schema_version := 1,
        payload := Payload,
        partition_key := Partition,
        producer_id := Producer,
        event_id := EventId,
        idempotency_key := Idem
    } = Event,
    ConvSeq
) ->
    case msg_journal_c2c_event:decode(Payload) of
        {ok, Row} ->
            Envelope = #{
                partition_key => Partition,
                producer_id => Producer,
                event_id => EventId,
                idempotency_key => Idem,
                enterprise_admitted => maps:get(enterprise_admitted, Event, false)
            },
            route_shape(Destination, Envelope, ConvSeq, Row);
        _ ->
            {error, unsupported_committed_delivery}
    end;
deliver_committed(_, _, _) ->
    {error, unsupported_committed_delivery}.

%% PG30 残余收口（quote/burn 停库期 realtime 投递面）：decode 匹配拆三形态。
%% A+D 轨已把 quote/reply 与阅后即焚放行进受理白名单与 WAL body
%% （reply_to/expire_secs additive），实时投递面此前只认纯 text 形态，
%% quote/burn 一律 unsupported——停库期连在线实时投递都没有。三形态共用
%% 同一信封授权复核与 notify 出口；e2ee 密文与任何 action 元数据保持排除
%% （E2EE=属主 TODO，勿放宽）。

route_shape(
    Destination,
    #{enterprise_admitted := true} = Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := <<>>,
        <<"msg_type">> := <<"text">>,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"expire_at">> := null,
        <<"reply_to_msg_id">> := null,
        <<"reply_to_from_id">> := null,
        <<"reply_snippet">> := null,
        <<"enterprise_attribution">> := #{<<"sender_kind">> := Kind}
    } = Row
) when
    Kind =:= <<"human">> orelse Kind =:= <<"application">> orelse Kind =:= <<"system">>
->
    %% human/application/system 三种归属同一道门：信封身份复核（verified_notify）
    %% 不变，正文 origin 与归属的一致性由 enterprise_text 逐类钉死。
    verified_notify(
        Destination, Envelope, ConvSeq, Row#{enterprise_admitted => true}, From, To, Id, <<>>
    );
%% 组织单聊（明文，默认构建）：携带会话键，正文按个人文本契约判定。
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := MsgType,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"expire_at">> := ExpireAt,
        <<"reply_to_msg_id">> := ReplyId,
        <<"reply_to_from_id">> := ReplyFrom,
        <<"reply_snippet">> := ReplySnippet,
        <<"conversation_kind">> := ?ORG_DIRECT,
        <<"conversation_id">> := ConvId
    } = Row
) when
    is_integer(ConvId),
    ConvId > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    (MsgType =:= <<"text">> orelse MsgType =:= <<"quote">>),
    (ExpireAt =:= null orelse is_binary(ExpireAt)),
    (ReplyId =:= null orelse (is_binary(ReplyId) andalso byte_size(ReplyId) > 0)),
    (ReplyFrom =:= null orelse (is_integer(ReplyFrom) andalso ReplyFrom > 0)),
    (ReplySnippet =:= null orelse is_binary(ReplySnippet))
->
    verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
%% Organization direct confirmed plaintext attachments retain their own
%% conversation keys and the recipient membership/visibility gate. Do not
%% route them through the personal attachment envelope.
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := Type,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"expire_at">> := null,
        <<"reply_to_msg_id">> := null,
        <<"reply_to_from_id">> := null,
        <<"reply_snippet">> := null,
        <<"conversation_kind">> := ?ORG_DIRECT,
        <<"conversation_id">> := ConvId
    } = Row
) when
    is_integer(ConvId),
    ConvId > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    (Type =:= <<"image">> orelse Type =:= <<"file">>)
->
    verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
%% 组织单聊（密文信封）：不解码载荷，只验证信封形状。
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := MsgType,
        <<"action">> := <<>>,
        <<"e2ee">> := E2EE,
        <<"expire_at">> := null,
        <<"reply_to_msg_id">> := null,
        <<"reply_to_from_id">> := null,
        <<"reply_snippet">> := null,
        <<"conversation_kind">> := ?ORG_DIRECT,
        <<"conversation_id">> := ConvId,
        <<"payload_json">> := PayloadJson
    } = Row
) when
    is_integer(ConvId),
    ConvId > 0,
    is_map(E2EE),
    map_size(E2EE) > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    (MsgType =:= <<"text">> orelse MsgType =:= <<"quote">>),
    is_binary(PayloadJson)
->
    case imboy_policy:encrypted_message_body(MsgType, E2EE, PayloadJson) of
        true ->
            verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
        false ->
            {error, unsupported_committed_delivery}
    end;
%% 形态一：普通文本或已确认的个人图片。
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := Type,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"expire_at">> := null,
        <<"reply_to_msg_id">> := null,
        <<"reply_to_from_id">> := null,
        <<"reply_snippet">> := null
    } = Row
) when
    byte_size(Did) > 0, Type =:= <<"text">> orelse Type =:= <<"image">> orelse Type =:= <<"file">>
->
    verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
%% 形态二：reply/quote（reply_to_msg_id 非空且三键结构合法；expire_at 不钉
%% 死——受理面允许 quote+burn 组合，OR 语义交由 notify 的 eligible_body 判）。
%% msg_type=quote 是受理面 MessageClass 的另一半，正文走 quote_text。
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := MsgType,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"reply_to_msg_id">> := ReplyId,
        <<"reply_to_from_id">> := ReplyFrom,
        <<"reply_snippet">> := ReplySnippet
    } = Row
) when
    byte_size(Did) > 0 andalso (MsgType =:= <<"text">> orelse MsgType =:= <<"quote">>) andalso
        is_binary(ReplyId) andalso byte_size(ReplyId) > 0 andalso
        (ReplyFrom =:= null orelse (is_integer(ReplyFrom) andalso ReplyFrom > 0)) andalso
        (ReplySnippet =:= null orelse is_binary(ReplySnippet))
->
    verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
%% 形态三：burn（expire_at 非 null 且为合法时戳——严格晚于受理时间，即
%% 受理面 accepted_at + 正 TTL 的镜像不变量；纯 burn 形态 reply 三键为 null，
%% reply+burn 组合已由形态二接住）。
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := MsgType,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"expire_at">> := ExpireAt,
        <<"reply_to_msg_id">> := null,
        <<"reply_to_from_id">> := null,
        <<"reply_snippet">> := null
    } = Row
) when
    byte_size(Did) > 0 andalso (MsgType =:= <<"text">> orelse MsgType =:= <<"quote">>) andalso
        is_binary(ExpireAt) andalso byte_size(ExpireAt) > 0
->
    case burn_expire_valid(ExpireAt, maps:get(<<"accepted_at">>, Row, null)) of
        true ->
            verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
        false ->
            {error, unsupported_committed_delivery}
    end;
%% 形态四：面聊记录分享卡（T17，#325）——纯定位形态：信封无引用三键、
%% 无焚毁期限、无 E2EE；正文逐键与受理面
%% msg_c2c_journal_payload:valid_talk_record_card 镜像。
route_shape(
    Destination,
    Envelope,
    ConvSeq,
    #{
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"msg_id">> := Id,
        <<"sender_did">> := Did,
        <<"msg_type">> := <<"talk_record_card">>,
        <<"action">> := <<>>,
        <<"e2ee">> := null,
        <<"expire_at">> := null,
        <<"reply_to_msg_id">> := null,
        <<"reply_to_from_id">> := null,
        <<"reply_snippet">> := null
    } = Row
) when
    byte_size(Did) > 0
->
    verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did);
route_shape(_, _, _, _) ->
    {error, unsupported_committed_delivery}.

verified_notify(Destination, Envelope, ConvSeq, Row, From, To, Id, Did) ->
    ExpectedEventId = msg_journal_c2c_event:event_id(#{
        from_id => From, sender_did => Did, msg_id => Id
    }),
    case
        maps:get(partition_key, Envelope) =:= msg_journal_writer:c2c_partition_key(From, To) andalso
            maps:get(producer_id, Envelope) =:= integer_to_binary(From) andalso
            maps:get(idempotency_key, Envelope) =:=
                msg_journal_writer:c2c_idempotency_key(From, Did, Id) andalso
            maps:get(event_id, Envelope) =:= ExpectedEventId
    of
        true -> deliver(Destination, To, Row, ConvSeq);
        false -> {error, committed_delivery_mismatch}
    end.

deliver({online, Tenant}, To, Row, Seq) ->
    notify(Tenant, To, Row, Seq, immediate);
deliver({offline, To}, To, Row, Seq) ->
    case delivery_gate(Row, To) of
        ok ->
            case maps:get(<<"expire_at">>, Row, null) of
                null ->
                    build_envelope(To, Row, Seq, Seq);
                Expiry ->
                    case
                        elib_dt:rfc3339_to(Expiry, millisecond) >
                            erlang:system_time(millisecond)
                    of
                        true -> build_envelope(To, Row, Seq, Seq);
                        false -> expired
                    end
            end;
        {error, _} = Error ->
            Error
    end;
deliver(
    {read_source, Sender, Reader, MsgId},
    Reader,
    #{<<"from_id">> := Sender, <<"msg_id">> := MsgId} = Row,
    Seq
) ->
    deliver({offline, Reader}, Reader, Row, Seq);
deliver(_, _, _, _) ->
    {error, committed_delivery_mismatch}.

%% Online notification exit. Also called directly by the stop-gap backlog
%% compensator (msg_journal_backlog_delivery) for journal-projected staging
%% rows; the envelope contract is identical there.
notify(Tenant, To, Row, ConvSeq) ->
    notify(Tenant, To, Row, ConvSeq, backlog).

notify(Tenant, To, Row, ConvSeq, Mode) ->
    case delivery_gate(Row, To) of
        ok ->
            Partition = msg_journal_writer:c2c_partition_key(maps:get(<<"from_id">>, Row), To),
            Committed = committed_observed(Partition, ConvSeq),
            case build_envelope(To, Row, ConvSeq, Committed) of
                {ok, Envelope} ->
                    Frame = imboy_message_helper:encode_json(Envelope),
                    Members = pending_routes(Mode, Tenant, To, Row, imboy_syn:list_by_uid(To)),
                    lists:foreach(
                        fun({Pid, {_Dtype, Did}}) ->
                            message_ds:offer_journal_c2c(Pid, Tenant, To, Did, Frame)
                        end,
                        Members
                    ),
                    {ok, {online_routes, length(Members)}};
                Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

%% Organization direct delivery is gated by the ordered member fence and the
%% visibility start at the message's accepted time. Personal rows pass through.
delivery_gate(Row, To) ->
    case maps:get(<<"conversation_kind">>, Row, null) of
        null ->
            ok;
        ?ORG_DIRECT ->
            ConvId = maps:get(<<"conversation_id">>, Row, null),
            From = maps:get(<<"from_id">>, Row, null),
            AcceptedAt = maps:get(<<"accepted_at">>, Row, null),
            case
                is_integer(ConvId) andalso ConvId > 0 andalso
                    is_integer(From) andalso From > 0 andalso
                    is_integer(To) andalso To > 0 andalso
                    is_binary(AcceptedAt)
            of
                true ->
                    case elib_dt:rfc3339_to(AcceptedAt, millisecond) of
                        Ms when is_integer(Ms) ->
                            case
                                organization_direct_conversation_access_ds:deliver_conversation(
                                    ConvId, To, From, Ms
                                )
                            of
                                ok -> ok;
                                {error, _} -> {error, organization_delivery_forbidden}
                            end;
                        _ ->
                            {error, organization_delivery_forbidden}
                    end;
                false ->
                    {error, organization_delivery_forbidden}
            end;
        _ ->
            {error, organization_delivery_forbidden}
    end.

%% Suppress only positive device receipts. Unknown status keeps the original
%% at-least-once offer and its per-socket authorization checks.
pending_routes(immediate, _, _, _, Members) ->
    Members;
pending_routes(backlog, _, _, _, []) ->
    [];
pending_routes(
    backlog,
    Tenant,
    To,
    #{<<"from_id">> := From, <<"sender_did">> := Sender, <<"msg_id">> := Id},
    Members
) when
    is_integer(From), is_binary(Sender), is_binary(Id)
->
    Target = msg_journal_c2c_event:event_id(#{from_id => From, sender_did => Sender, msg_id => Id}),
    Devices = lists:usort([D || {_, {_, D}} <- Members]),
    try
        msg_journal_route_ops:confirmed_c2c_devices(
            Target, Tenant, To, Devices, min(timeout(), 100)
        )
    of
        {ok, Confirmed, _} when is_list(Confirmed) ->
            [M || {_, {_, D}} = M <- Members, not lists:member(D, Confirmed)];
        _ ->
            Members
    catch
        error:undef -> Members;
        exit:_ -> Members
    end;
pending_routes(backlog, _, _, _, Members) ->
    Members.

build_envelope(To, Row, ConvSeq, Committed) ->
    case maps:get(<<"conversation_kind">>, Row, null) of
        ?ORG_DIRECT ->
            build_organization_envelope(To, Row, ConvSeq, Committed);
        null ->
            build_personal_envelope(To, Row, ConvSeq, Committed);
        _ ->
            {error, unsupported_committed_delivery}
    end.

build_personal_envelope(To, Row, ConvSeq, Committed) ->
    Body = jsone:decode(maps:get(<<"payload_json">>, Row), [{object_format, map}]),
    case eligible_body(Body, To, maps:get(<<"sender_did">>, Row), Row) of
        true ->
            delivery_envelope(Body, Row, ConvSeq, Committed);
        false ->
            {error, unsupported_committed_delivery}
    end.

build_organization_envelope(To, Row, ConvSeq, Committed) ->
    case organization_payload(To, Row) of
        {ok, Body} ->
            delivery_envelope(Body, Row, ConvSeq, Committed);
        error ->
            {error, unsupported_committed_delivery}
    end.

delivery_envelope(Body, Row, ConvSeq, Committed) ->
    Created = elib_dt:rfc3339_to(maps:get(<<"created_at">>, Row), millisecond),
    Server = elib_dt:rfc3339_to(maps:get(<<"server_ts">>, Row), millisecond),
    case is_integer(Created) andalso is_integer(Server) of
        true ->
            Msg = message_ds:offline_envelope(<<"C2C">>, Row#{
                <<"id">> => maps:get(<<"msg_id">>, Row),
                <<"payload">> => Body,
                <<"conv_seq">> => ConvSeq,
                <<"committed_seq">> => Committed
            }),
            {ok, Msg#{<<"created_at">> => Created, <<"server_ts">> => Server}};
        false ->
            {error, invalid_delivery_timestamp}
    end.

%% Plaintext bodies are decoded and checked against the text contract; E2EE
%% rows keep payload_json opaque (binary) and are never JSON-decoded here.
organization_payload(To, Row) ->
    From = maps:get(<<"from_id">>, Row, undefined),
    ToId = maps:get(<<"to_id">>, Row, undefined),
    Id = maps:get(<<"msg_id">>, Row, undefined),
    Did = maps:get(<<"sender_did">>, Row, <<>>),
    MsgType = maps:get(<<"msg_type">>, Row, <<>>),
    Action = maps:get(<<"action">>, Row, <<>>),
    E2EE = maps:get(<<"e2ee">>, Row, null),
    ExpireAt = maps:get(<<"expire_at">>, Row, null),
    ConvId = maps:get(<<"conversation_id">>, Row, null),
    ShapeOk =
        is_integer(From) andalso From > 0 andalso
            is_integer(ToId) andalso ToId =:= To andalso
            is_binary(Id) andalso byte_size(Id) > 0 andalso
            is_binary(Did) andalso byte_size(Did) > 0 andalso
            lists:member(MsgType, [<<"text">>, <<"quote">>, <<"image">>, <<"file">>]) andalso
            Action =:= <<>> andalso
            is_integer(ConvId) andalso ConvId > 0,
    case ShapeOk of
        false ->
            error;
        true ->
            PayloadJson = maps:get(<<"payload_json">>, Row, <<>>),
            case E2EE of
                null ->
                    case ExpireAt =:= null orelse is_binary(ExpireAt) of
                        false ->
                            error;
                        true ->
                            case json_map(PayloadJson) of
                                {ok, Body} ->
                                    case eligible_body(Body, To, Did, Row) of
                                        true -> {ok, Body};
                                        false -> error
                                    end;
                                error ->
                                    error
                            end
                    end;
                Map when is_map(Map), map_size(Map) > 0 ->
                    case
                        (MsgType =:= <<"text">> orelse MsgType =:= <<"quote">>) andalso
                            ExpireAt =:= null andalso
                            reply_shape_ok(Row) andalso
                            is_binary(PayloadJson) andalso
                            imboy_policy:encrypted_message_body(MsgType, Map, PayloadJson)
                    of
                        true -> {ok, PayloadJson};
                        false -> error
                    end;
                _ ->
                    error
            end
    end.

json_map(Bin) when is_binary(Bin) ->
    try jsone:decode(Bin, [{object_format, map}]) of
        Map when is_map(Map) -> {ok, Map};
        _ -> error
    catch
        _:_ -> error
    end;
json_map(_) ->
    error.

reply_shape_ok(Row) ->
    ReplyId = maps:get(<<"reply_to_msg_id">>, Row, null),
    ReplyFrom = maps:get(<<"reply_to_from_id">>, Row, null),
    Snippet = maps:get(<<"reply_snippet">>, Row, null),
    (ReplyId =:= null orelse (is_binary(ReplyId) andalso byte_size(ReplyId) > 0)) andalso
        (ReplyFrom =:= null orelse (is_integer(ReplyFrom) andalso ReplyFrom > 0)) andalso
        (Snippet =:= null orelse is_binary(Snippet)).

%% PG30 残余收口：原 ordinary_text 拆为 eligible_body——原文本判定 OR reply
%% 判定 OR burn 判定。加密与 action 元数据在这里先钉死排除：route_committed
%% 的解码层已排除，停库积压补投直调 notify 时没有解码层，此处兜同一道门；
%% 绝不 reinterpret 加密或 action 元数据（保持原注释精神）。
eligible_body(Body, To, Did, #{<<"msg_type">> := Type, <<"from_id">> := From} = Row) when
    Type =:= <<"image">>; Type =:= <<"file">>
->
    attachment_scope_shape(Row) andalso
        maps:get(<<"action">>, Row, <<>>) =:= <<>> andalso
        maps:get(<<"e2ee">>, Row, null) =:= null andalso
        case maps:get(<<"conversation_kind">>, Row, null) of
            ?ORG_DIRECT -> msg_c2c_image_logic:valid_typed_body(Type, Body, From, To, Did);
            _ -> msg_c2c_image_logic:valid_body(Type, Body, From, To, Did)
        end;
eligible_body(Body, To, Did, Row) when is_map(Body) ->
    MetadataOrdinary =
        maps:get(<<"e2ee">>, Row, null) =:= null andalso
            maps:get(<<"action">>, Row, <<>>) =:= <<>>,
    MetadataOrdinary andalso body_eligible(Body, To, Did, Row);
eligible_body(_, _, _, _) ->
    false.

%% Org attachment replay keeps the exact org conversation and the plain
%% attachment's admission metadata (no quote/burn/encrypted/action fields).
attachment_scope_shape(Row) ->
    case maps:get(<<"conversation_kind">>, Row, null) of
        null ->
            true;
        ?ORG_DIRECT ->
            Conv = maps:get(<<"conversation_id">>, Row, null),
            is_integer(Conv) andalso Conv > 0 andalso
                maps:get(<<"expire_at">>, Row, null) =:= null andalso
                maps:get(<<"reply_to_msg_id">>, Row, null) =:= null andalso
                maps:get(<<"reply_to_from_id">>, Row, null) =:= null andalso
                maps:get(<<"reply_snippet">>, Row, null) =:= null;
        _ ->
            false
    end.

%% 卡片行只认卡片形态（其余四支不适用）；非卡片行也不得借卡片通道——
%% 两侧都与受理面的 MessageClass 逐键镜像。
body_eligible(Body, To, Did, #{<<"msg_type">> := <<"talk_record_card">>}) ->
    card_eligible(Body, To, Did);
body_eligible(Body, To, Did, Row) ->
    enterprise_text(Body, Row) orelse ordinary_text(Body, To, Did) orelse
        reply_eligible(Body, To, Did, Row) orelse burn_eligible(Body, To, Did, Row).

%% #325 面聊记录卡片（T17 分享卡）：纯定位形态，键集与受理面白名单镜像
%% （content/title/record_id + 基础键，无引用/焚毁元数据）；形态校验复用
%% msg_c2c_journal_payload:valid_talk_record_card。
card_eligible(Body, To, Did) ->
    Allowed = [
        <<"peer_id">>,
        <<"sender_did">>,
        <<"sender_dtype">>,
        <<"content">>,
        <<"title">>,
        <<"record_id">>
    ],
    plain_body_envelope(Body, To, Did, Allowed) andalso
        msg_c2c_journal_payload:valid_talk_record_card(Body).

enterprise_text(
    #{<<"text">> := Text, <<"content">> := Text, <<"origin">> := Origin} = Body,
    #{
        enterprise_admitted := true,
        <<"from_id">> := From,
        <<"enterprise_attribution">> := #{
            <<"sender_kind">> := <<"human">>,
            <<"source_kind">> := Domain,
            <<"source_id">> := Source
        }
    }
) when
    map_size(Body) =:= 3, is_binary(Text), byte_size(Text) > 0
->
    case {Domain, Origin} of
        {<<"application">>, #{
            <<"kind">> := <<"enterprise_application">>,
            <<"application_id">> := Source,
            <<"sender_kind">> := <<"human">>,
            <<"sender_user_id">> := From
        }} ->
            true;
        {<<"integration_system">>, #{
            <<"kind">> := <<"integration_system">>,
            <<"integration_system_id">> := Source,
            <<"sender_kind">> := <<"human">>,
            <<"sender_user_id">> := From
        }} ->
            true;
        _ ->
            false
    end;
%% 应用代发：origin 只有来源三键、没有 sender_user_id（与
%% enterprise_message_payload:origin/4 的 application 态逐键一致）；多一个键
%% 即视为形态异常，不放行。
enterprise_text(
    #{<<"text">> := Text, <<"content">> := Text, <<"origin">> := Origin} = Body,
    #{
        enterprise_admitted := true,
        <<"enterprise_attribution">> := #{
            <<"sender_kind">> := <<"application">>,
            <<"source_kind">> := <<"application">>,
            <<"source_id">> := Source
        }
    }
) when
    map_size(Body) =:= 3, is_binary(Text), byte_size(Text) > 0
->
    Origin =:=
        #{
            <<"kind">> => <<"enterprise_application">>,
            <<"application_id">> => Source,
            <<"sender_kind">> => <<"application">>
        };
%% 系统身份（仅 integration_system 域）：origin 四键含注册时快照的展示名。
enterprise_text(
    #{<<"text">> := Text, <<"content">> := Text, <<"origin">> := Origin} = Body,
    #{
        enterprise_admitted := true,
        <<"enterprise_attribution">> := #{
            <<"sender_kind">> := <<"system">>,
            <<"source_kind">> := <<"integration_system">>,
            <<"source_id">> := Source
        }
    }
) when
    map_size(Body) =:= 3, is_binary(Text), byte_size(Text) > 0
->
    case Origin of
        #{
            <<"kind">> := <<"integration_system">>,
            <<"integration_system_id">> := Source,
            <<"sender_kind">> := <<"system">>,
            <<"system_display_name">> := Name
        } ->
            is_binary(Name) andalso byte_size(Name) > 0;
        _ ->
            false
    end;
enterprise_text(_, _) ->
    false.

%% Flutter carries the recipient in peer_id and websocket_handler stamps
%% sender_did/sender_dtype. A nested action, burn, quote or AI directive is
%% outside this narrowly admitted payload even if its outer msg_type is text.
ordinary_text(
    #{<<"forwarded">> := true, <<"original_type">> := Type, <<"original_msg_id">> := Id} = Body,
    To,
    Did
) when
    (Type =:= <<"c2c">> orelse Type =:= <<"c2g">>), is_binary(Id), byte_size(Id) > 0
->
    Text = maps:without([<<"forwarded">>, <<"original_type">>, <<"original_msg_id">>], Body),
    eligible_text(Text, To, Did, [<<"text">>, <<"content">>], []);
ordinary_text(Body, To, Did) ->
    eligible_text(Body, To, Did, [<<"text">>, <<"content">>], []).

%% reply/quote 形态：信封 reply 三键结构完整（msg_id 非空 binary；
%% from_id null 或正整数；snippet null 或 binary——受理面透传 null）+ 正文
%% 仍按受理面白名单是一条可读文本。
reply_eligible(Body, To, Did, Row) ->
    reply_keys_complete(Row) andalso extended_text(Body, To, Did).

reply_keys_complete(#{
    <<"reply_to_msg_id">> := ReplyId,
    <<"reply_to_from_id">> := ReplyFrom,
    <<"reply_snippet">> := Snippet
}) ->
    is_binary(ReplyId) andalso byte_size(ReplyId) > 0 andalso
        (ReplyFrom =:= null orelse is_integer(ReplyFrom) andalso ReplyFrom > 0) andalso
        (Snippet =:= null orelse is_binary(Snippet));
reply_keys_complete(_) ->
    false.

%% burn 形态：expire_at 非 null 合法时戳（严格晚于受理时间）+ 正文仍按受理面
%% 白名单可读（不给加密/富媒体正文借 burn 通道带出）。
burn_eligible(Body, To, Did, Row) ->
    extended_text(Body, To, Did) andalso
        burn_expire_valid(
            maps:get(<<"expire_at">>, Row, null), maps:get(<<"accepted_at">>, Row, null)
        ).

%% burn 时戳合法性：expire_at 可解析为 RFC3339 且严格晚于受理时间（受理面
%% accepted_at + valid_expire_secs>0 的镜像不变量；零/负 TTL 视为非法）。
burn_expire_valid(ExpireAt, AcceptedAt) ->
    case
        {
            elib_dt:rfc3339_to(ExpireAt, millisecond),
            elib_dt:rfc3339_to(AcceptedAt, millisecond)
        }
    of
        {ExpireMs, AcceptedMs} when is_integer(ExpireMs), is_integer(AcceptedMs) ->
            ExpireMs > AcceptedMs;
        _ ->
            false
    end.

%% quote/burn 形态正文：受理面 journal_plain_text 白名单的镜像——文本三键
%% 互斥（text/content/quote_text），白名单 = 基础键 ∪ quote/burn 回声键。
%% 白名单外键或非文本正文（图片、文件、AI 指令……）一律不投。
extended_text(Body, To, Did) ->
    TextKeys = [<<"text">>, <<"content">>, <<"quote_text">>],
    Metadata = [
        <<"reply_to">>,
        <<"expire_secs">>,
        <<"burn">>,
        <<"burn_after_ms">>,
        <<"quote_msg">>,
        <<"quote_msg_author_name">>
    ],
    eligible_text(Body, To, Did, TextKeys, Metadata).

eligible_text(Body, To, Did, TextKeys, Metadata) ->
    Allowed = [<<"peer_id">>, <<"sender_did">>, <<"sender_dtype">> | TextKeys] ++ Metadata,
    case maps:values(maps:with(TextKeys, Body)) of
        [Text] when is_binary(Text), byte_size(Text) > 0 ->
            plain_body_envelope(Body, To, Did, Allowed);
        _ ->
            false
    end.

%% 受理白名单的信封复核（键集、peer 配对、sender 回声一致性）——
%% text/quote/卡片三族共用一份（#325 的 card_eligible 与 eligible_text 同构）。
plain_body_envelope(Body, To, Did, Allowed) ->
    ToBinary = integer_to_binary(To),
    Peer = maps:get(<<"peer_id">>, Body, ToBinary),
    map_size(maps:without(Allowed, Body)) =:= 0 andalso
        (Peer =:= ToBinary orelse Peer =:= To) andalso
        maps:get(<<"sender_did">>, Body, Did) =:= Did andalso
        is_binary(maps:get(<<"sender_dtype">>, Body, <<>>)).

%% This runs INSIDE the selected native Cowboy connection. The registered DID
%% is a routing hint; match it against the authenticated socket and the signed
%% session grant. No PostgreSQL or cached-authorization fallback.
authorized_recipient(
    Tenant,
    Uid,
    Did,
    #{current_uid := Uid, auth_did := Did, journal_session_lease := Lease} = State
) when
    is_integer(Uid), Uid > 0, is_binary(Did), byte_size(Did) > 0
->
    try
        native = maps:get(surface, State, native),
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        {ok,
            #{
                aud := session,
                actor := Uid,
                device := Did,
                tenant := Tenant,
                expires_at_ms := Expiry
            } = Proof} =
            msg_journal_auth_lease:verify(Lease, State, ordinary_session),
        Remaining = Expiry - erlang:system_time(millisecond),
        true = Remaining > 0,
        {ok, ok, _Leader} = msg_journal_route_ops:check_session_lease(
            Proof, min(Remaining, timeout())
        ),
        %% Re-check both the signed wall-clock and recipient VM monotonic deadlines.
        {ok, CurrentProof} = msg_journal_auth_lease:verify(Lease, State, ordinary_session),
        true = msg_journal_ws_session:same_authority(Proof, CurrentProof),
        true
    catch
        Class:Reason ->
            logger:warning("Journal recipient authorization failed: ~p:~p", [Class, Reason]),
            false
    end;
authorized_recipient(_, _, _, _) ->
    false.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

%% Delivery-time committed observation (freeze §2): partition high water mapped
%% through the active cutover, cached <=1s. Never below the delivered event's
%% own conv_seq — that event just reached Ra quorum, so the high water is at
%% least it even when the cached observation is momentarily stale.
committed_observed(Partition, ConvSeq) ->
    case msg_journal_device_ack:committed_for_partition(Partition, timeout()) of
        {ok, Committed} when Committed >= ConvSeq -> Committed;
        _ -> ConvSeq
    end.
