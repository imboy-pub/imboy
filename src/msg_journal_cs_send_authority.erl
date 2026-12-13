-module(msg_journal_cs_send_authority).
-moduledoc "Resolve the Ra-owned seat and content policy for customer-service sends.".

-export([resolve/2, ownership_key/1, admission_key/1, admission_value/1, decode_admission/1]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(MAX_SMALL, 16#7fffffff).
-define(ID(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_ID)).
-define(POS32(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_SMALL)).

-type scope() :: msg_journal_cs_conversation_revision:scope().

-spec ownership_key(scope()) -> binary().
ownership_key(Scope) -> related_key(<<"owner">>, Scope).

-spec admission_key(scope()) -> binary().
admission_key(Scope) -> related_key(<<"admission">>, Scope).

related_key(Kind, Scope) ->
    <<"cs-conversation:", Suffix/binary>> = msg_journal_cs_conversation_revision:scope_key(Scope),
    <<"cs-conversation-", Kind/binary, $:, Suffix/binary>>.

%% A future cutover must derive this value from the canonical consent and
%% retention-policy facts and fence every update before publishing it to Ra.
-spec admission_value(map()) -> {ok, binary()} | {error, invalid_cs_admission}.
admission_value(#{
    session_id := Session,
    policy_id := Policy,
    policy_version := PolicyVersion,
    retention_days := Days,
    key_version := Version,
    consent_at := ConsentAt,
    consent_sha256 := <<_:256>> = Consent
}) when
    ?ID(Session), ?ID(Policy), ?POS32(PolicyVersion), ?POS32(Days), ?POS32(Version), ?ID(ConsentAt)
->
    {ok,
        <<1, Session:64, Policy:64, PolicyVersion:32, Days:32, Version:32, ConsentAt:64,
            Consent/binary>>};
admission_value(_) ->
    {error, invalid_cs_admission}.

-spec resolve(scope(), pos_integer()) -> {ok, map()} | {error, term()}.
resolve(Scope, Actor) ->
    ScopeKey = msg_journal_cs_conversation_revision:scope_key(Scope),
    OwnerKey = ownership_key(Scope),
    AdmissionKey = admission_key(Scope),
    case journal_revision_guard:read_states([ScopeKey, OwnerKey, AdmissionKey]) of
        {ok, #{
            ScopeKey := {resolved, ConvRev, <<1, 1, Actor:64, Identity:64>> = ConvValue},
            OwnerKey := {resolved, OwnerRev, <<"owned">>},
            AdmissionKey := {resolved, AdmissionRev, Value}
        }} when
            ?ID(Identity), ?ID(ConvRev), ?ID(OwnerRev), ?ID(AdmissionRev)
        ->
            case decode_admission(Value) of
                {ok, Admission} ->
                    Fences = [
                        {ScopeKey, ConvRev, ConvValue},
                        {OwnerKey, OwnerRev, <<"owned">>},
                        {AdmissionKey, AdmissionRev, Value}
                    ],
                    assemble(Scope, Actor, Identity, Admission, Fences);
                {error, _} = Error ->
                    Error
            end;
        {ok, #{ScopeKey := {resolved, _, <<1, 0>>}}} ->
            {error, cs_conversation_closed};
        {ok, #{ScopeKey := {resolved, _, <<1, 1, Other:64, _:64>>}}} when Other =/= Actor ->
            {error, cs_conversation_seat_mismatch};
        {ok, _} ->
            {error, cs_send_authority_unavailable};
        {error, _} = Error ->
            Error
    end.

decode_admission(
    <<1, Session:64, Policy:64, PolicyVersion:32, Days:32, Version:32, ConsentAt:64,
        Consent:32/binary>>
) when
    ?ID(Session), ?ID(Policy), ?POS32(PolicyVersion), ?POS32(Days), ?POS32(Version), ?ID(ConsentAt)
->
    {ok, #{
        session_id => Session,
        policy_id => Policy,
        policy_version => PolicyVersion,
        retention_days => Days,
        key_version => Version,
        consent_at => ConsentAt,
        consent_sha256 => Consent
    }};
decode_admission(_) ->
    {error, invalid_cs_admission}.

assemble({Org, Workspace, _}, Actor, Identity, Admission, Fences) ->
    case cs_pg_journal_workspace:precondition(Org, Workspace) of
        {ok, WorkspaceStatus} ->
            assemble_seat(Org, Workspace, Actor, Identity, Admission, [WorkspaceStatus | Fences]);
        {error, _} = Error ->
            Error
    end.

assemble_seat(Org, Workspace, Actor, Identity, Admission, Fences) ->
    case cs_pg_journal_seat_authority:precondition(Org, Identity, Actor) of
        {ok, Seat} ->
            case
                msg_journal_organization_member_revision:workspace_preconditions(
                    Org, Workspace, Actor
                )
            of
                {ok, Parent} ->
                    case cs_pg_journal_policy:precondition(Org, Workspace) of
                        {ok, PolicyFence, CurrentPolicy} ->
                            Authorized = Admission#{
                                identity => Identity,
                                expected_revisions => [Seat, PolicyFence | Fences] ++ Parent
                            },
                            {ok, maps:merge(Authorized, CurrentPolicy)};
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.
