-module(msg_journal_cs_widget_authority).
-moduledoc "Resolve exact Widget credential fences without reading PostgreSQL.".

-export([
    resolve/4,
    owned_context/4,
    keys/3,
    installation_key/1,
    token_key/2,
    session_key/1,
    installation_value/2,
    token_value/4,
    session_value/4
]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(ID(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_ID)).
-define(MAX_SECRET_BYTES, 1024).

-type operation() :: read | send.

%% This is a precheck, never an admission decision. A Journal command must
%% recheck all fences and the token deadline at its own acceptance timestamp.
%% Only a guarded PG enrollment may publish the three positive states.
-spec resolve(operation(), pos_integer(), pos_integer(), binary()) -> {ok, map()} | {error, term()}.
resolve(Operation, Installation, Session, Secret) when
    (Operation =:= read orelse Operation =:= send),
    ?ID(Installation),
    ?ID(Session),
    is_binary(Secret),
    byte_size(Secret) > 0,
    byte_size(Secret) =< ?MAX_SECRET_BYTES
->
    Digest = binary:encode_hex(crypto:hash(sha256, Secret)),
    Keys = keys(Installation, Session, Digest),
    case journal_revision_guard:read_states(tuple_to_list(Keys)) of
        {ok, States} ->
            case check_facts(Operation, Keys, States, erlang:system_time(millisecond)) of
                {ok, Access} -> verify_workspace(Access);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end;
resolve(_, _, _, _) ->
    {error, visit_token_invalid}.

verify_workspace(#{scope := {Org, Workspace, _}, expected_revisions := Revisions} = Access) ->
    Key = cs_pg_journal_widget_default:key(Org),
    Value = cs_pg_journal_widget_default:value(Workspace),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, Revision, Value}}} when ?ID(Revision) ->
            case cs_pg_journal_workspace:precondition(Org, Workspace) of
                {ok, Active} ->
                    {ok, Access#{
                        expected_revisions := [{Key, Revision, Value}, Active | Revisions]
                    }};
                {error, _} = Error ->
                    Error
            end;
        {ok, _} ->
            {error, widget_default_workspace_unavailable};
        {error, _} = Error ->
            Error
    end.

%% Shared owned-context precheck; the Journal validates the same facts atomically.
-spec owned_context(operation(), pos_integer(), pos_integer(), binary()) ->
    {ok, map()} | {error, term()}.
owned_context(Operation, Installation, Session, Secret) ->
    case resolve(Operation, Installation, Session, Secret) of
        {ok, Access} -> admission(Access, Installation, Session, Secret);
        {error, _} = Error -> Error
    end.

admission(
    #{scope := {Org, _, _} = Scope, expected_revisions := Revisions} = Access,
    Installation,
    Session,
    Secret
) ->
    Owner = msg_journal_cs_send_authority:ownership_key(Scope),
    AdmissionKey = msg_journal_cs_send_authority:admission_key(Scope),
    Life = msg_journal_organization_lifecycle_revision:key(Org),
    case
        {
            application:get_env(imboy, journal_lease_tenant),
            journal_revision_guard:read_states([Owner, AdmissionKey, Life])
        }
    of
        {
            {ok, {dedicated, Tenant}},
            {ok, #{
                Owner := {resolved, OR, <<"owned">>},
                Life := {resolved, LR, <<"active">>},
                AdmissionKey := {resolved, AR, Value}
            }}
        } when
            is_binary(Tenant), byte_size(Tenant) > 0, ?ID(OR), ?ID(LR), ?ID(AR)
        ->
            case msg_journal_cs_send_authority:decode_admission(Value) of
                {ok, #{session_id := Session} = Admission} ->
                    Proof = #{
                        tenant => Tenant,
                        installation_id => Installation,
                        session_id => Session,
                        token_sha256 => crypto:hash(sha256, Secret)
                    },
                    Fences = [
                        {Owner, OR, <<"owned">>},
                        {Life, LR, <<"active">>},
                        {AdmissionKey, AR, Value}
                        | Revisions
                    ],
                    {ok, Access#{
                        admission => Admission, proof => Proof, expected_revisions := Fences
                    }};
                _ ->
                    {error, invalid_cs_response_admission}
            end;
        {_, {error, _} = Error} ->
            Error;
        _ ->
            {error, cs_send_authority_unavailable}
    end.

-spec keys(pos_integer(), pos_integer(), binary()) -> {binary(), binary(), binary()}.
keys(Installation, Session, Digest) when
    ?ID(Installation), ?ID(Session), is_binary(Digest), byte_size(Digest) =:= 64
->
    {installation_key(Installation), token_key(Installation, Digest), session_key(Session)}.

-spec installation_key(pos_integer()) -> binary().
installation_key(Installation) when ?ID(Installation) ->
    <<"cs-widget-installation:", (integer_to_binary(Installation))/binary>>.

-spec token_key(pos_integer(), binary()) -> binary().
token_key(Installation, Digest) when
    ?ID(Installation), is_binary(Digest), byte_size(Digest) =:= 64
->
    <<"cs-widget-token:", (integer_to_binary(Installation))/binary, $:, Digest/binary>>.

-spec session_key(pos_integer()) -> binary().
session_key(Session) when ?ID(Session) ->
    <<"cs-widget-session:", (integer_to_binary(Session))/binary>>.

%% The installation snapshot captures the same active workspace selected
%% by the existing visitor contract, not a client-supplied workspace.
installation_value(Org, Workspace) when ?ID(Org), ?ID(Workspace) ->
    <<1, Org:64, Workspace:64>>.

token_value(Org, Token, Contact, ExpiresAtMs) when
    ?ID(Org), ?ID(Token), ?ID(Contact), ?ID(ExpiresAtMs)
->
    <<1, Org:64, Token:64, Contact:64, ExpiresAtMs:64>>.

session_value(Org, Workspace, Conversation, #{contact_id := Contact, status := Status}) when
    ?ID(Org), ?ID(Workspace), ?ID(Conversation), ?ID(Contact)
->
    <<1, Org:64, Workspace:64, Conversation:64, Contact:64, (status_code(Status)):8>>.

status_code(queued) -> 1;
status_code(active) -> 2;
status_code(closed) -> 3.

check_facts(Operation, {Install, Token, Session}, States, Now) ->
    case
        {
            maps:get(Install, States, missing),
            maps:get(Token, States, missing),
            maps:get(Session, States, missing)
        }
    of
        {
            {resolved, IRev, <<1, Org:64, Workspace:64>> = IValue},
            {resolved, TRev, <<1, Org:64, TokenId:64, Contact:64, Expiry:64>> = TValue},
            {resolved, SRev,
                <<1, Org:64, Workspace:64, Conversation:64, Contact:64, Status:8>> = SValue}
        } when
            ?ID(Org),
            ?ID(Workspace),
            ?ID(TokenId),
            ?ID(Contact),
            ?ID(Conversation),
            ?ID(Expiry),
            ?ID(IRev),
            ?ID(TRev),
            ?ID(SRev)
        ->
            Fences = [{Install, IRev, IValue}, {Token, TRev, TValue}, {Session, SRev, SValue}],
            finish(Operation, Status, Now, #{
                scope => {Org, Workspace, Conversation},
                contact_id => Contact,
                token_id => TokenId,
                expires_at_ms => Expiry,
                expected_revisions => Fences
            });
        _ ->
            {error, visit_token_invalid}
    end.

finish(_, _, Now, #{expires_at_ms := Expiry}) when Now >= Expiry -> {error, token_expired};
finish(send, 3, _, _) -> {error, session_already_closed};
finish(_, Status, _, Reply) when Status =:= 1; Status =:= 2; Status =:= 3 -> {ok, Reply};
finish(_, _, _, _) -> {error, visit_token_invalid}.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

exact_binding_and_expiry_test() ->
    {Install, Token, Session} = Keys = keys(4, 5, binary:copy(<<"0">>, 64)),
    States = #{
        Install => {resolved, 1, installation_value(1, 2)},
        Token => {resolved, 2, token_value(1, 6, 7, 999)},
        Session => {resolved, 3, session_value(1, 2, 3, #{contact_id => 7, status => active})}
    },
    ?assertMatch(
        {ok, #{
            scope := {1, 2, 3},
            contact_id := 7,
            token_id := 6,
            expected_revisions := [_, _, _]
        }},
        check_facts(send, Keys, States, 998)
    ),
    ?assertEqual({error, token_expired}, check_facts(send, Keys, States, 999)),
    ?assertEqual(
        {error, visit_token_invalid},
        check_facts(
            read,
            Keys,
            States#{Token := {pending, 4}},
            998
        )
    ),
    ?assertEqual(
        {error, visit_token_invalid},
        check_facts(
            read,
            Keys,
            States#{Token := {resolved, 4, token_value(9, 6, 7, 999)}},
            998
        )
    ),
    ?assertEqual(
        {error, visit_token_invalid},
        check_facts(
            read,
            Keys,
            States#{
                Session :=
                    {resolved, 4, session_value(1, 2, 3, #{contact_id => 8, status => active})}
            },
            998
        )
    ),
    ?assertEqual(
        {error, visit_token_invalid},
        check_facts(
            read,
            Keys,
            States#{Install := {resolved, 4, installation_value(1, 9)}},
            998
        )
    ),
    Closed = States#{
        Session := {resolved, 4, session_value(1, 2, 3, #{contact_id => 7, status => closed})}
    },
    ?assertEqual({error, session_already_closed}, check_facts(send, Keys, Closed, 998)),
    ?assertMatch({ok, _}, check_facts(read, Keys, Closed, 998)).

-endif.
