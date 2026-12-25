-module(msg_journal_channel_projection).
-moduledoc "Materialize verified channel feed events inside the projector transaction.".
-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(
    Conn,
    Partition,
    Seq,
    #{
        partition_key := Partition,
        partition_seq := Seq,
        event_type := <<"event.fenced.v1">>,
        schema_version := 1,
        producer_id := Producer,
        accepted_at_ms := Stamp,
        payload := Payload
    } = Event
) when is_integer(Stamp), Stamp > 0, is_binary(Producer), is_binary(Payload) ->
    case msg_journal_route_lease:verify_fenced_event(Event, msg_journal_projector:timeout_ms()) of
        {ok, ok, _} ->
            project_verified(
                Conn,
                Partition,
                Producer,
                Stamp,
                json:decode(Payload),
                maps:get(enterprise_admitted, Event, false)
            );
        Other ->
            elib_pg:abort({rollback, {channel_feed_event_not_verified, Other}})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_channel_feed_event}).

project_verified(
    Conn,
    Partition,
    Producer,
    Stamp,
    #{
        <<"domain">> := <<"channel_feed">>,
        <<"channel_id">> := Channel,
        <<"message_id">> := Message,
        <<"actor_id">> := Actor
    } = Payload,
    Enterprise
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Message),
    Message > 0,
    is_integer(Actor),
    Actor > 0
->
    ActorBin = integer_to_binary(Actor),
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when Producer =:= ActorBin ->
            Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
            case imboy_journal:fenced_event_partition(Tenant, Scope) of
                Partition ->
                    ok = set_projection_channel(Conn, Channel),
                    At = elib_dt:to_rfc3339(Stamp),
                    Outcome = channel_message_repo:project_feed_tx(
                        Conn, Channel, Message, Actor, At, Payload
                    ),
                    ok = project_enterprise(Conn, Channel, Message, Actor, At, Payload, Enterprise),
                    case Outcome of
                        already_projected ->
                            ok;
                        ok ->
                            ok = stage_review(Conn, Channel, Message, Actor, Payload),
                            channel_message_ds:stage_feed_notice(
                                Conn, Channel, Message, Stamp, Payload
                            )
                    end;
                _ ->
                    elib_pg:abort({rollback, channel_feed_partition_mismatch})
            end;
        _ ->
            elib_pg:abort({rollback, channel_feed_identity_mismatch})
    end;
project_verified(_, _, _, _, _, _) ->
    elib_pg:abort({rollback, invalid_channel_feed_payload}).

project_enterprise(
    Conn,
    Channel,
    Row,
    Actor,
    At,
    #{
        <<"kind">> := <<"publish">>,
        <<"msg_type">> := Type,
        <<"message_payload">> := Body,
        <<"enterprise_attribution">> := #{
            <<"organization_id">> := Org,
            <<"msg_id">> := Id
        } = Attribution
    },
    true
) when is_binary(Id), byte_size(Id) > 0 ->
    case
        enterprise_channel_message_repo:project_tx(
            Conn, Row, Channel, Org, Actor, Id, Type, Body, At
        )
    of
        ok ->
            case
                enterprise_message_origin_repo:project_channel_tx(
                    Conn, Id, Row, Actor, Channel, Attribution
                )
            of
                ok ->
                    ok;
                {error, Reason} ->
                    elib_pg:abort({rollback, {enterprise_origin_projection_failed, Reason}})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, {enterprise_channel_projection_failed, Reason}})
    end;
project_enterprise(_, _, _, _, _, #{<<"enterprise_attribution">> := _}, _) ->
    elib_pg:abort({rollback, untrusted_enterprise_channel_origin});
project_enterprise(_, _, _, _, _, _, false) ->
    ok;
project_enterprise(_, _, _, _, _, _, _) ->
    elib_pg:abort({rollback, invalid_enterprise_channel_origin}).

stage_review(
    Conn,
    Channel,
    Message,
    Actor,
    #{
        <<"kind">> := Kind, <<"content">> := Content, <<"review_hits">> := [_ | _] = Hits
    } = Payload
) when (Kind =:= <<"publish">> orelse Kind =:= <<"edit">>), is_binary(Content) ->
    Version =
        case Kind of
            <<"publish">> -> <<>>;
            <<"edit">> -> maps:get(<<"revision">>, Payload)
        end,
    case
        moderation_policy:enqueue_channel_tx(Conn, Message, Channel, Actor, Content, Version, Hits)
    of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {channel_feed_review_failed, Reason}})
    end;
stage_review(_, _, _, _, #{<<"review_hits">> := []}) ->
    ok;
stage_review(_, _, _, _, #{<<"review_hits">> := _}) ->
    elib_pg:abort({rollback, invalid_channel_feed_review});
stage_review(_, _, _, _, _) ->
    ok.

set_projection_channel(Conn, Channel) ->
    Sql = <<"SELECT set_config('imboy.channel_feed_projection',$1,true) AS channel">>,
    Id = integer_to_binary(Channel),
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [#{<<"channel">> := Id}]} -> ok;
        Other -> elib_pg:abort({rollback, {channel_feed_projection_context_failed, Other}})
    end.
