-module(msg_journal_s2c_notice_projection).
-moduledoc "Project recipient-bound WAL notices into the S2C inbox.".

-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(
    Conn,
    Partition,
    Seq,
    #{
        partition_key := Partition,
        partition_seq := Seq,
        event_id := EventId,
        event_type := <<"delivery.recipient.v1">>,
        schema_version := 1,
        payload := Encoded
    } = Event
) ->
    case msg_journal_route:request(verify_recipient, [Event, msg_journal_projector:timeout_ms()]) of
        {ok, {ok, {_Tenant, Recipient}}, _Leader} ->
            project_verified(Conn, EventId, Recipient, json:decode(Encoded));
        Other ->
            elib_pg:abort({rollback, {recipient_notice_not_verified, Other}})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_recipient_notice}).

project_verified(Conn, EventId, Recipient, #{
    <<"from_id">> := Sender, <<"action">> := Action, <<"payload">> := Payload
}) when is_integer(Sender), Sender >= 0, is_binary(Action), is_map(Payload) ->
    case msg_journal_s2c_notice:owns_action(Action) of
        true ->
            MsgId = msg_journal_s2c_notice:projection_id(EventId, Recipient),
            ok = msg_s2c_repo:insert_journal_notice_tx(
                Conn, MsgId, Sender, Recipient, Action, Payload
            );
        false ->
            elib_pg:abort({rollback, unsupported_recipient_notice})
    end;
project_verified(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_recipient_notice}).
