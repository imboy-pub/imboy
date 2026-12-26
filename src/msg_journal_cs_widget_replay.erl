-module(msg_journal_cs_widget_replay).
-moduledoc "Read a Widget history page with the current visitor token and exact Journal authority.".
-export([page/5]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(SEQ(N), (is_integer(N) andalso N >= 0 andalso N =< ?MAX_ID)).

-spec page(non_neg_integer(), pos_integer(), pos_integer(), binary(), map()) ->
    {ok, map()} | {error, term()}.
page(
    Org,
    Installation,
    Session,
    Secret,
    #{after_seq := After, limit := Limit, through_seq := Upper} = Cursor
) when
    ?SEQ(After),
    is_integer(Limit),
    Limit > 0,
    Limit =< 64,
    (Upper =:= latest orelse (?SEQ(Upper) andalso Upper >= After))
->
    case msg_journal_cs_widget_authority:owned_context(read, Installation, Session, Secret) of
        {ok, #{scope := {DerivedOrg, _, _}} = Access} when Org =:= 0; Org =:= DerivedOrg ->
            case imboy_policy:cached_effective_features() of
                {ok, #{enterprise_business := true, customer_service := true}} ->
                    authorized(Access, Session, Cursor);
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
page(_, _, _, _, _) ->
    {error, {invalid_param, after_seq}}.

authorized(
    #{scope := Scope, proof := #{tenant := Tenant} = Proof, expected_revisions := Fences},
    Session,
    Cursor
) ->
    Key = msg_journal_cs_conversation_revision:scope_key(Scope),
    Request = (maps:with([after_seq, limit, through_seq], Cursor))#{
        scope => Key,
        session_id => Session,
        expected_revisions => Fences
    },
    Partition = imboy_journal:fenced_event_partition(Tenant, Key),
    Reply = msg_journal_route:request(cs_widget_replay, [
        Request, Proof, msg_journal_projector:timeout_ms()
    ]),
    case msg_journal_cs_seat_replay:present_page(Reply, Scope, Session, Partition, Request) of
        {ok, #{messages := Rows, next_after := Next} = Page} ->
            {ok, (maps:remove(next_after, Page))#{
                messages := lists:map(fun visitor_view/1, Rows),
                next_after_seq => Next
            }};
        {error, _} = Error ->
            Error
    end.

visitor_view(#{wal_seq := Seq} = Row) ->
    Public = maps:with(
        [
            id,
            client_msg_id,
            sender_type,
            sender_contact_id,
            sender_business_identity_id,
            body,
            created_at,
            assets
        ],
        Row
    ),
    Public#{partition_seq => Seq}.
