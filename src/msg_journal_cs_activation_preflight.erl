-module(msg_journal_cs_activation_preflight).
-include("generated/imboy_product_features.hrl").
-moduledoc "Inspect a frozen customer-service enrollment without granting write ownership.".

-export([check/2, with_checked_scope/3]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(ID(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_ID)).
-define(ENROLLMENT, <<
    "SELECT journal_cs_enrollment_id AS cutover_id, journal_cs_inventory_count AS expected_count,"
    " journal_cs_enrollment_session_id AS session_id, journal_cs_owned AS owned"
    " FROM public.enterprise_conversation WHERE (organization_id,workspace_id,id)=($1,$2,$3)"
>>).
-define(ACTIVE_SESSION, <<
    "SELECT id FROM public.customer_service_session"
    " WHERE (organization_id,workspace_id,conversation_id,id)=($1,$2,$3,$4) AND status='active'"
>>).

%% The result is diagnostic, not a capability and not safe to persist as
%% authoritative configuration. Activation must re-read all facts under
%% their mutation fences before taking ownership.
-spec check(msg_journal_cs_conversation_revision:scope(), pos_integer()) ->
    {ok, map()} | {error, term()}.
check(Scope, Timeout) ->
    with_checked_scope(Scope, Timeout, fun(_Conn, Enrollment) -> {ok, Enrollment} end).

-spec with_checked_scope(
    msg_journal_cs_conversation_revision:scope(),
    pos_integer(),
    fun((pid(), map()) -> T)
) -> T | {error, term()}.
with_checked_scope({Org, Workspace, Conversation} = Scope, Timeout, Work) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    is_integer(Timeout),
    Timeout > 0,
    is_function(Work, 2)
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            case
                elib_pg:with_tx(fun(Conn) ->
                    {ok, Enrollment} = check_tx(Conn, Scope, Tenant, Deadline),
                    Work(Conn, Enrollment)
                end)
            of
                {rollback, {error, _} = Error} -> Error;
                {rollback, Reason} -> {error, Reason};
                Result -> Result
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end;
with_checked_scope(_, _, _) ->
    {error, invalid_cs_activation_preflight}.

check_tx(Conn, {Org, Workspace, Conversation} = Scope, Tenant, Deadline) ->
    lock_parents(Conn, Org, Workspace),
    ok = require(msg_journal_cs_conversation_revision:lock_tx(Conn, Scope)),
    Args = [Org, Workspace, Conversation],
    #{<<"cutover_id">> := Cutover, <<"expected_count">> := Count, <<"session_id">> := Session} =
        Enrollment = enrollment(Conn, Args),
    _ = one(Conn, ?ACTIVE_SESSION, Args ++ [Session], cs_enrolled_session_inactive),
    {active, Actor, Seat} = seat(Conn, Scope),
    ok = member(Conn, Org, Workspace, Actor),
    Policy = policy(Conn, Scope),
    ok = consent(Conn, Scope),
    ok = ready(Tenant, Scope, Cutover, Count, Deadline),
    {ok, #{
        cutover_id => Cutover,
        reserved_count => Count,
        session_id => Session,
        actor => Actor,
        business_identity_id => Seat,
        policy => Policy,
        owned => maps:get(<<"owned">>, Enrollment)
    }}.

lock_parents(Conn, Org, Workspace) ->
    _ = one(
        Conn,
        <<
            "SELECT id FROM public.organization WHERE id=$1 AND status='active'"
            " FOR NO KEY UPDATE"
        >>,
        [Org],
        organization_inactive
    ),
    _ = one(
        Conn,
        <<
            "SELECT id FROM public.workspace WHERE id=$1 AND organization_id=$2"
            " AND status='active' FOR UPDATE"
        >>,
        [Workspace, Org],
        workspace_inactive
    ),
    ok.

enrollment(Conn, Args) ->
    case one(Conn, ?ENROLLMENT, Args, cs_enrollment_not_found) of
        #{
            <<"cutover_id">> := <<_:256>>,
            <<"expected_count">> := Count,
            <<"session_id">> := Session,
            <<"owned">> := Owned
        } = Enrollment when
            is_integer(Count), Count >= 0, ?ID(Session), is_boolean(Owned)
        ->
            Enrollment;
        _ ->
            abort(cs_enrollment_not_found)
    end.

seat(Conn, Scope) ->
    case require(cs_pg_journal_authority:snapshot(Conn, Scope)) of
        {active, _, _} = Active -> Active;
        _ -> abort(cs_enrolled_seat_inactive)
    end.

member(Conn, Org, Workspace, Actor) ->
    _ = one(
        Conn,
        <<
            "SELECT user_id FROM public.organization_member WHERE organization_id=$1"
            " AND user_id=$2 AND status='active' AND role IN ('owner','admin','member')"
        >>,
        [Org, Actor],
        organization_membership_revoked
    ),
    case require(workspace_member_repo:direct_active_tx(Conn, Workspace, Actor)) of
        true -> ok;
        false -> abort(workspace_membership_revoked)
    end.

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
policy(Conn, {Org, Workspace, _}) ->
    case require(eb_pg_store:latest_policy_in(Conn, Org, Workspace, <<"enterprise_message">>)) of
        #{id := Id, version := Version, retention_days := Days} when
            ?ID(Id), ?ID(Version), is_integer(Days), Days > 0
        ->
            #{id => Id, version => Version, retention_days => Days};
        _ ->
            abort(invalid_cs_retention_policy)
    end.

consent(Conn, {Org, Workspace, Conversation}) ->
    Row = require(eb_pg_store:fetch_conversation_in(Conn, Org, Workspace, Conversation)),
    require(eb_consent:gate(maps:with([notice_version, consent_at, consent_subject], Row), any)).
-else.
policy(_, _) -> abort(feature_disabled).
consent(_, _) -> abort(feature_disabled).
-endif.

ready(Tenant, Scope, Cutover, Count, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Budget when Budget > 0 ->
            Key = msg_journal_cs_conversation_revision:scope_key(Scope),
            require(
                ready_reply(
                    msg_journal_route:request(cs_legacy_reservation, [Tenant, Key, status, Budget]),
                    Cutover,
                    Count
                )
            );
        _ ->
            abort(cs_activation_preflight_timeout)
    end.

ready_reply(
    {ok, #{cutover_id := Id, phase := ready, expected_count := Count, reserved_count := Count}, _},
    Id,
    Count
) ->
    ok;
ready_reply({ok, {error, Reason}, _}, _, _) ->
    {error, Reason};
ready_reply({error, _} = Error, _, _) ->
    Error;
ready_reply({timeout, _}, _, _) ->
    {error, cs_activation_preflight_timeout};
ready_reply(_, _, _) ->
    {error, cs_enrollment_reservations_not_ready}.

one(Conn, Sql, Args, Missing) ->
    case require(elib_pg:query(Conn, Sql, Args)) of
        [Row] -> Row;
        [] -> abort(Missing);
        _ -> abort(invalid_cs_activation_snapshot)
    end.

require(ok) -> ok;
require({ok, Value}) -> Value;
require({error, Reason}) -> abort(Reason).

-spec abort(term()) -> no_return().
abort(Reason) -> elib_pg:abort({rollback, {error, Reason}}).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

ready_reply_test() ->
    Id = <<0:256>>,
    Ready = #{cutover_id => Id, phase => ready, expected_count => 2, reserved_count => 2},
    ?assertEqual(ok, ready_reply({ok, Ready, leader}, Id, 2)),
    ?assertEqual(
        {error, cs_enrollment_reservations_not_ready},
        ready_reply({ok, Ready#{phase := pending}, leader}, Id, 2)
    ),
    ?assertEqual(
        {error, cs_enrollment_reservations_not_ready},
        ready_reply({ok, Ready#{reserved_count := 1}, leader}, Id, 2)
    ),
    ?assertEqual(
        {error, cs_enrollment_reservations_not_ready},
        ready_reply({ok, Ready, leader}, <<1:256>>, 2)
    ),
    ?assertEqual(
        {error, unsupported_machine_version},
        ready_reply({ok, {error, unsupported_machine_version}, leader}, Id, 2)
    ).
-endif.
