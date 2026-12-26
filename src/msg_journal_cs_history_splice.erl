-module(msg_journal_cs_history_splice).
-moduledoc "Explicitly recover an authorized reclaimed CS history window from its verified PG projection.".
-export([read/2]).

-include("generated/imboy_product_features.hrl").

-define(MAX_ID, 16#7fffffffffffffff).
-define(SEQ(N), (is_integer(N) andalso N >= 0 andalso N =< ?MAX_ID)).

-type source() ::
    {seat, msg_journal_cs_conversation_revision:scope(), map()}
    | {widget, non_neg_integer(), pos_integer(), pos_integer(), binary()}.

-spec read(source(), map()) -> {ok, map()} | {error, term()}.
read(Source, #{after_seq := After, through_seq := Through, limit := Limit}) when
    ?SEQ(After), ?SEQ(Through), Through > After, is_integer(Limit), Limit > 0, Limit =< 64
->
    Deadline = erlang:monotonic_time(millisecond) + min(msg_journal_projector:timeout_ms(), 5000),
    case imboy_policy:cached_effective_features() of
        {ok, #{enterprise_business := true, customer_service := true}} ->
            case authorize(Source) of
                {ok, Context} -> recover(Context, After, Through, Limit, Deadline);
                {error, _} = Error -> Error
            end;
        {ok, _} ->
            {error, feature_disabled};
        {error, _} ->
            {error, cs_journal_unavailable}
    end;
read(_, _) ->
    {error, invalid_cs_history_range}.

authorize({seat, {Org, Ws, Conv} = Scope, Auth}) when
    ?SEQ(Org), Org > 0, ?SEQ(Ws), Ws > 0, ?SEQ(Conv), Conv > 0, is_map(Auth)
->
    case msg_journal_ws_session:proof(Auth) of
        {ok, #{aud := session, actor := Actor, tenant := Tenant} = Proof} ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} ->
                    case msg_journal_cs_send_authority:resolve(Scope, Actor) of
                        {ok, #{session_id := Session, expected_revisions := Fences}} ->
                            {ok, context(Scope, Session, Proof, Fences, seat)};
                        {error, _} = Error ->
                            Error
                    end;
                _ ->
                    {error, cs_journal_tenant_mismatch}
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_cs_session_proof}
    end;
authorize({widget, Org, Installation, Session, Secret}) ->
    case msg_journal_cs_widget_authority:owned_context(read, Installation, Session, Secret) of
        {ok, #{
            scope := {DerivedOrg, _, _} = Scope,
            contact_id := Contact,
            expected_revisions := Fences,
            proof := Proof
        }} when Org =:= 0; Org =:= DerivedOrg ->
            {ok, context(Scope, Session, Proof, Fences, {widget, Contact})};
        {ok, _} ->
            {error, visit_token_invalid};
        {error, _} = Error ->
            Error
    end;
authorize(_) ->
    {error, invalid_cs_history_source}.

context(Scope, Session, #{tenant := Tenant} = Proof, Fences, Audience) ->
    Key = msg_journal_cs_conversation_revision:scope_key(Scope),
    #{
        scope => Scope,
        session => Session,
        proof => Proof,
        audience => Audience,
        partition => imboy_journal:fenced_event_partition(Tenant, Key),
        request => #{scope => Key, session_id => Session, expected_revisions => Fences}
    }.

recover(#{request := Base} = Context, After, Through, Limit, Deadline) ->
    Request = Base#{after_seq => After, through_seq => Through, limit => Limit},
    case prove_gap(Context, Request, Deadline) of
        {ok, Floor} when Floor > After ->
            Last = min(min(Floor, Through), After + Limit),
            verify_after_read(Context, Request, After + 1, Last, Through, Deadline);
        {ok, _} ->
            {error, cs_history_gap_unverified};
        {error, _} = Error ->
            Error
    end.

verify_after_read(
    #{scope := Scope, session := Session, partition := Partition, audience := Audience} = Context,
    Request,
    First,
    Last,
    Through,
    Deadline
) ->
    PgDeadline = min(Deadline, erlang:monotonic_time(millisecond) + 1500),
    Untrusted =
        case cs_pg_journal_history:read(Scope, Session, Partition, First, Last, PgDeadline) of
            {ok, Rows} -> render(Rows, Scope, Audience, Last, Through);
            {error, _} = Error -> Error
        end,
    %% A change to any authorization fact during the PG read invalidates its result.
    case prove_gap(Context, Request, Deadline) of
        {ok, CurrentFloor} when CurrentFloor >= Last -> Untrusted;
        {ok, _} -> {error, cs_history_gap_unverified};
        {error, _} = Rejected -> Rejected
    end.

prove_gap(#{proof := Proof, audience := Audience}, Request, Deadline) ->
    case imboy_dependency_guard:remaining_ms(Deadline) of
        0 ->
            {error, cs_journal_timeout};
        Remaining ->
            Reply =
                case Audience of
                    seat ->
                        msg_journal_route:request(cs_conversation_replay, [
                            Request, Proof, Remaining
                        ]);
                    {widget, _} ->
                        msg_journal_route:request(cs_widget_replay, [Request, Proof, Remaining])
                end,
            case Reply of
                {ok, {error, {sequence_reclaimed, Floor}}, _} when ?SEQ(Floor) -> {ok, Floor};
                {ok, {error, Reason}, _} -> {error, Reason};
                {ok, {ok, _}, _} -> {error, cs_history_gap_unverified};
                {error, _} = Error -> Error;
                _ -> {error, cs_journal_unavailable}
            end
    end.

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
render(Rows, Scope, Audience, Last, Through) ->
    case present(Rows, Scope, Audience, eb_env_keyring:key_ref(), [], []) of
        {ok, Messages, Tombstones} ->
            {ok, #{
                messages => Messages,
                tombstones => Tombstones,
                next_after_seq => Last,
                through_seq => Through,
                has_more => Last < Through
            }};
        {error, _} = Error ->
            Error
    end.

present([], _, _, _, Messages, Tombstones) ->
    {ok, lists:reverse(Messages), lists:reverse(Tombstones)};
present([#{<<"seq">> := Seq} = Row | Rest], Scope, Audience, Ring, Messages, Tombstones) ->
    case present_row(Row, Scope, Audience, Ring) of
        {message, Message} ->
            present(Rest, Scope, Audience, Ring, [Message | Messages], Tombstones);
        {tombstone, Tombstone} ->
            present(Rest, Scope, Audience, Ring, Messages, [Tombstone | Tombstones]);
        error ->
            {error, {cs_pg_history_invalid_row, Seq}}
    end.

present_row(
    #{
        <<"message_id">> := Id,
        <<"seq">> := Seq,
        <<"journal_event_id">> := <<"fenced-event:", _:64/binary>>,
        <<"status">> := Status
    } = Row,
    Scope,
    Audience,
    Ring
) when ?SEQ(Id), Id > 0 ->
    case allowed_sender(Row, Audience) of
        true when Status =:= <<"hidden">>; Status =:= <<"expired">> ->
            {tombstone, #{id => Id, partition_seq => Seq, status => Status}};
        true when Status =:= <<"visible">> ->
            open_row(Row, Scope, Audience, Ring);
        _ ->
            error
    end;
present_row(_, _, _, _) ->
    error.

allowed_sender(#{<<"sender_type">> := <<"business_identity">>}, _) ->
    true;
allowed_sender(#{<<"sender_type">> := <<"contact">>, <<"sender_contact_id">> := Contact}, seat) ->
    ?SEQ(Contact) andalso Contact > 0;
allowed_sender(
    #{<<"sender_type">> := <<"contact">>, <<"sender_contact_id">> := Contact}, {widget, Contact}
) ->
    true;
allowed_sender(_, _) ->
    false.

open_row(
    #{
        <<"message_id">> := Id,
        <<"body_cipher">> := Cipher,
        <<"key_version">> := Version,
        <<"aad_hash">> := Aad
    } = Row,
    {Org, Ws, Conv} = Scope,
    Audience,
    {ok, Keyring}
) when is_binary(Cipher) ->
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
        {ok, Body} -> {message, message_view(Row, Scope, Audience, Body)};
        {error, _} -> error
    end;
open_row(_, _, _, _) ->
    error.

message_view(
    #{<<"message_id">> := Id, <<"seq">> := Seq, <<"journal_event_id">> := Event} = Row,
    {Org, Ws, Conv},
    Audience,
    Body
) ->
    Fields = [
        sender_type, sender_contact_id, sender_business_identity_id, client_msg_id, created_at
    ],
    Public = maps:from_list([{K, maps:get(atom_to_binary(K), Row)} || K <- Fields]),
    Base = Public#{id => Id, body => Body, assets => []},
    case Audience of
        seat ->
            Base#{
                organization_id => Org,
                workspace_id => Ws,
                conversation_id => Conv,
                actor_user_id => maps:get(<<"actor_user_id">>, Row),
                wal_seq => Seq,
                wal_event_id => Event
            };
        {widget, _} ->
            Base#{partition_seq => Seq}
    end.

-else.
render(_, _, _, _, _) -> {error, feature_disabled}.
-endif.
