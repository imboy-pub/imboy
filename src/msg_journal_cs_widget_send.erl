-module(msg_journal_cs_widget_send).
-moduledoc "Submit Widget visitor text with current Journal authority and a stable receipt.".
-export([send/5, route/1]).

-define(ID(N), (is_integer(N) andalso N > 0 andalso N =< 16#7fffffffffffffff)).

-spec send(pos_integer(), pos_integer(), pos_integer(), binary(), map()) ->
    {ok, map()} | {error, term()}.
send(
    Org,
    Installation,
    Session,
    Secret,
    #{client_msg_id := Client, body := Body, asset_ids := []} = Input
) when
    (Org =:= 0 orelse ?ID(Org)),
    ?ID(Installation),
    ?ID(Session),
    is_binary(Client),
    byte_size(Client) > 0,
    byte_size(Client) =< 256,
    is_binary(Body),
    byte_size(Body) > 0,
    byte_size(Body) =< 16000
->
    Deadline =
        erlang:monotonic_time(millisecond) +
            application:get_env(imboy_journal, default_timeout, 5000),
    case msg_journal_cs_widget_authority:owned_context(send, Installation, Session, Secret) of
        {ok, #{scope := {DerivedOrg, _, _}} = Access} when Org =:= 0; Org =:= DerivedOrg ->
            case imboy_policy:cached_effective_features() of
                {ok, #{enterprise_business := true, customer_service := true}} ->
                    with_admission(Access, Session, Input, Deadline);
                {ok, _} ->
                    {error, feature_disabled};
                {error, _} ->
                    {error, cs_journal_unavailable}
            end;
        {ok, _} ->
            {error, visit_token_invalid};
        {error, _} = Error ->
            Error
    end;
send(_, _, _, _, #{asset_ids := [_ | _]}) ->
    {error, cs_journal_asset_reservation_unavailable};
send(_, _, _, _, _) ->
    {error, invalid_cs_widget_payload}.

-spec route(pos_integer()) -> wal | pg | unavailable.
route(Session) when ?ID(Session) ->
    Key = msg_journal_cs_widget_authority:session_key(Session),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, _, <<1, _:256, _:8>>}}} -> wal;
        {ok, #{Key := missing}} -> unowned(Session);
        {error, _} -> unowned(Session);
        _ -> unavailable
    end;
route(_) ->
    unavailable.

unowned(Session) ->
    Sql = <<
        "SELECT NOT COALESCE((to_jsonb(s)->>'journal_widget_authority')::boolean,false)"
        " AND NOT COALESCE((to_jsonb(c)->>'journal_cs_owned')::boolean,false)"
        " AND (to_jsonb(c)->>'journal_cs_enrollment_id') IS NULL AS unowned"
        " FROM public.customer_service_session s JOIN public.enterprise_conversation c"
        " ON (c.organization_id,c.workspace_id,c.id)=(s.organization_id,s.workspace_id,s.conversation_id)"
        " WHERE s.id=$1"
    >>,
    case elib_pg:query(Sql, [Session]) of
        {ok, [#{<<"unowned">> := true}]} -> pg;
        {ok, []} -> pg;
        _ -> unavailable
    end.

with_admission(
    #{
        scope := Scope,
        contact_id := Contact,
        expected_revisions := Fences,
        admission := Admission,
        proof := Proof
    },
    Session,
    #{client_msg_id := Client, body := Body} = Input,
    Deadline
) ->
    Key = msg_journal_cs_accepted_event:request_key(Client),
    Digest = crypto:hash(
        sha256, term_to_binary({Scope, Session, Contact, Client, Body}, [deterministic])
    ),
    Request = #{
        scope => msg_journal_cs_conversation_revision:scope_key(Scope),
        session_id => Session,
        expected_revisions => Fences,
        request_id => Key,
        request_sha256 => Digest
    },
    send_pending(Scope, Contact, Admission, Input, Request, Proof, Deadline).

send_pending(Scope, Contact, Admission, Input, Request, Proof, Deadline) ->
    case receipt(Request, Proof, Deadline) of
        missing ->
            case
                within(Deadline, fun(Time) ->
                    msg_journal_route:request(cs_widget_response, [Request, Proof, Time])
                end)
            of
                {ok, {ok, #{session_id := Session, head := Head} = Response}, _} when
                    Session =:= map_get(session_id, Request)
                ->
                    materialize(
                        Scope,
                        Contact,
                        Admission#{response_state => Response},
                        Input,
                        Head,
                        Request,
                        Proof,
                        Deadline
                    );
                Reply ->
                    journal_error(Reply)
            end;
        Other ->
            Other
    end.

materialize({Org, Workspace, _} = Scope, Contact, Admission, Input, Head, Request, Proof, Deadline) ->
    case msg_journal_cs_materializer:prepare_visitor(Scope, Contact, Admission, Input, Head) of
        {ok, #{id := Message} = Canonical, Effects} ->
            case msg_journal_cs_accepted_event:encode(Org, Workspace, Canonical, Effects) of
                {ok, Payload} ->
                    Compact = #{
                        request_sha256 => maps:get(request_sha256, Request),
                        value => <<1, Message:64>>
                    },
                    Append = Request#{
                        expected_head => Head, payload => Payload, receipt => Compact
                    },
                    case
                        within(Deadline, fun(Time) ->
                            msg_journal_route:request(append_cs_widget_event, [Append, Proof, Time])
                        end)
                    of
                        {ok, {ok, Result, _, _, _}, _} when
                            Result =:= committed; Result =:= duplicate
                        ->
                            case receipt(Request, Proof, Deadline) of
                                missing -> {error, cs_journal_unavailable};
                                Outcome -> Outcome
                            end;
                        Reply ->
                            journal_error(Reply)
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

receipt(#{request_sha256 := Digest} = Request, Proof, Deadline) ->
    case
        within(Deadline, fun(Time) ->
            msg_journal_route:request(cs_widget_receipt, [Request, Proof, Time])
        end)
    of
        {ok,
            {ok, #{
                request_sha256 := Digest,
                value := <<1, Message:64>>,
                partition_seq := Seq,
                accepted_at_ms := Stamp
            }},
            _} when ?ID(Message), ?ID(Seq), ?ID(Stamp) ->
            {ok, #{message_id => Message, partition_seq => Seq, accepted_at_ms => Stamp}};
        {ok, missing, _} ->
            missing;
        Reply ->
            journal_error(Reply)
    end.

within(Deadline, Call) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 -> Call(Remaining);
        _ -> {error, cs_journal_timeout}
    end.

journal_error({ok, {error, Reason}, _}) -> {error, Reason};
journal_error({error, _} = Error) -> Error;
journal_error({timeout, _}) -> {error, cs_journal_timeout};
journal_error(_) -> {error, cs_journal_unavailable}.
