-module(msg_journal_cs_seat_replay).
-moduledoc "Replay an owned customer-service Journal page through current seat authority.".
-export([page/3, present_page/5]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
-define(MAX_ID, 16#7fffffffffffffff).
-define(SEQ(V), (is_integer(V) andalso V >= 0 andalso V =< ?MAX_ID)).

%% Sequence cursors are independent of the existing PostgreSQL after_id cursor.
-spec page(msg_journal_cs_conversation_revision:scope(), map(), map()) ->
    {ok, map()} | {error, term()}.
page({Org, Ws, Conv} = Scope, Auth, #{after_seq := After, limit := Limit, through_seq := Upper}) when
    ?SEQ(Org),
    Org > 0,
    ?SEQ(Ws),
    Ws > 0,
    ?SEQ(Conv),
    Conv > 0,
    ?SEQ(After),
    is_integer(Limit),
    Limit > 0,
    Limit =< 64,
    (Upper =:= latest orelse (?SEQ(Upper) andalso Upper >= After))
->
    case msg_journal_ws_session:proof(Auth) of
        {ok, #{aud := session, actor := Actor, tenant := Tenant} = Proof} ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} -> authorized(Scope, Actor, Proof, After, Limit, Upper);
                _ -> {error, cs_journal_tenant_mismatch}
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_cs_session_proof}
    end;
page(_, _, _) ->
    {error, invalid_cs_replay_request}.

authorized(Scope, Actor, #{tenant := Tenant} = Proof, After, Limit, Upper) ->
    case msg_journal_cs_send_authority:resolve(Scope, Actor) of
        {ok, #{expected_revisions := Fences, session_id := Session}} ->
            Key = msg_journal_cs_conversation_revision:scope_key(Scope),
            Request = #{
                scope => Key,
                expected_revisions => Fences,
                after_seq => After,
                limit => Limit,
                through_seq => Upper
            },
            Partition = imboy_journal:fenced_event_partition(Tenant, Key),
            present_page(
                msg_journal_route:request(cs_conversation_replay, [
                    Request, Proof, msg_journal_projector:timeout_ms()
                ]),
                Scope,
                Session,
                Partition,
                Request
            );
        {error, _} = Error ->
            Error
    end.

present_page(
    {ok,
        {ok, #{
            head := Head,
            through_seq := Through,
            next_after := Next,
            has_more := More,
            events := Events
        }},
        _},
    Scope,
    Session,
    Partition,
    #{after_seq := After, limit := Limit, through_seq := Upper}
) when
    ?SEQ(Head),
    ?SEQ(Through),
    ?SEQ(Next),
    After =< Next,
    Next =< Through,
    Through =< Head,
    (Upper =:= latest orelse Upper =:= Through),
    More =:= (Next < Through),
    is_list(Events),
    length(Events) =< Limit,
    length(Events) =:= Next - After
->
    case present(Events, Scope, Session, Partition, After + 1) of
        {ok, Rows} ->
            {ok, #{
                messages => Rows,
                head => Head,
                through_seq => Through,
                next_after => Next,
                has_more => More
            }};
        {error, _} = Error ->
            Error
    end;
present_page({ok, {error, Reason}, _}, _, _, _, _) ->
    {error, Reason};
present_page({error, _} = Error, _, _, _, _) ->
    Error;
present_page(_, _, _, _, _) ->
    {error, cs_journal_replay_unavailable}.

present([], _, _, _, _) ->
    {ok, []};
present(Events, Scope, Session, Partition, Seq) ->
    case eb_env_keyring:key_ref() of
        {ok, Keyring} -> rows(Events, Scope, Session, Partition, Seq, Keyring, []);
        {error, _} -> {error, cs_keyring_unavailable}
    end.

rows([], _, _, _, _, _, Acc) ->
    {ok, lists:reverse(Acc)};
rows(
    [
        #{
            event_id := <<"fenced-event:", _:64/binary>> = EventId,
            partition_key := Partition,
            partition_seq := Seq,
            event_type := <<"event.fenced.v1">>,
            schema_version := 1,
            accepted_at_ms := Stamp,
            payload := Payload
        }
        | Tail
    ],
    {Org, Ws, Conv} = Scope,
    Session,
    Partition,
    Seq,
    Keyring,
    Acc
) when ?SEQ(Stamp), Stamp >= 1000 ->
    At = Stamp div 1000,
    case msg_journal_cs_accepted_event:decode(Payload, At) of
        {ok, #{
            scope := Scope,
            cs := #{session_id := Session},
            effects := #{asset_ids := []},
            material := #{
                message := #{
                    id := Id,
                    body_cipher := Cipher,
                    key_version := Version,
                    aad_hash := Aad
                } = Message
            }
        }} ->
            case
                eb_managed_crypto:open_message_body(
                    Org,
                    Ws,
                    Conv,
                    Id,
                    Cipher,
                    Version,
                    Aad,
                    Keyring#{key_version := Version}
                )
            of
                {ok, Text} ->
                    Public = maps:with(
                        [
                            id,
                            conversation_id,
                            sender_type,
                            sender_contact_id,
                            sender_business_identity_id,
                            actor_user_id,
                            client_msg_id
                        ],
                        Message
                    ),
                    Row = Public#{
                        organization_id => Org,
                        workspace_id => Ws,
                        body => Text,
                        created_at => At,
                        wal_seq => Seq,
                        wal_event_id => EventId,
                        assets => []
                    },
                    rows(Tail, Scope, Session, Partition, Seq + 1, Keyring, [Row | Acc]);
                {error, _} ->
                    {error, cs_replay_decryption_failed}
            end;
        _ ->
            {error, invalid_cs_replay_event}
    end;
rows(_, _, _, _, _, _, _) ->
    {error, invalid_cs_replay_event}.

-else.
page(_, _, _) -> {error, feature_disabled}.
present_page(_, _, _, _, _) -> {error, feature_disabled}.
-endif.
