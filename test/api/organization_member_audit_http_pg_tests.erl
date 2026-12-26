-module(organization_member_audit_http_pg_tests).

-moduledoc """
Real HTTP/JWT/PG closure for the T27 permission-change audit: owner
suspend / restore / offboard and member leave through the member lifecycle
API are replayable as metadata-only organization direct audit events.
""".

-include_lib("eunit/include/eunit.hrl").

-define(HTTP, organization_directory_http_support).
-define(FENCE, orgdm_memb_audit_fence).

member_audit_http_test_() ->
    {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}}.

setup() ->
    State = ?HTTP:setup_all(),
    Previous = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"orgdm-memb-audit-test">>}),
    ?FENCE = ets:new(?FENCE, [named_table, public, ordered_set]),
    {module, _} = code:ensure_loaded(imboy_journal),
    ok = meck:new(imboy_journal, [non_strict, passthrough, no_link]),
    ok = meck:expect(imboy_journal, revision_fence, 3, fun fence/3),
    State#{previous_tenant => Previous}.

cleanup(State) ->
    catch meck:unload(imboy_journal),
    catch ets:delete(?FENCE),
    case maps:get(previous_tenant, State) of
        {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
        undefined -> application:unset_env(imboy, journal_lease_tenant)
    end,
    ?HTTP:teardown_all(State).

cases(State) ->
    [
        {"owner suspend/restore/offboard and member leave are audited as metadata only", fun() ->
            lifecycle_audited(State)
        end},
        {"a member without the right cannot change permissions and no change is audited", fun() ->
            denial_leaves_no_change(State)
        end}
    ].

lifecycle_audited(State) ->
    #{org_id := Org, owner_user_id := Owner, m_root := Root, m_child := Child, m_dual := Dual} =
        maps:get(scope, State),
    ok = command(State, Owner, Org, Child, <<"suspend">>),
    ok = command(State, Owner, Org, Child, <<"restore">>),
    ok = command(State, Owner, Org, Root, <<"offboard">>),
    %% offboard addressed to oneself is a leave.
    ok = command(State, Dual, Org, Dual, <<"offboard">>),

    {ok, Events} = organization_direct_conversation_audit:replay_org(Org, #{<<"size">> => 100}),
    Suspend = permission_event(Events, <<"permission.member_suspend">>, Child),
    ?assertEqual(Owner, maps:get(<<"actor_user_id">>, Suspend)),
    ?assertEqual(<<"active">>, maps:get(<<"from_status">>, Suspend)),
    ?assertEqual(<<"suspended">>, maps:get(<<"to_status">>, Suspend)),
    ?assertEqual(<<"ok">>, maps:get(<<"result">>, Suspend)),
    ?assert(is_integer(maps:get(<<"occurred_at_ms">>, Suspend))),
    Restore = permission_event(Events, <<"permission.member_restore">>, Child),
    ?assertEqual(<<"suspended">>, maps:get(<<"from_status">>, Restore)),
    ?assertEqual(<<"active">>, maps:get(<<"to_status">>, Restore)),
    Remove = permission_event(Events, <<"permission.member_remove">>, Root),
    ?assertEqual(Owner, maps:get(<<"actor_user_id">>, Remove)),
    ?assertEqual(<<"removed">>, maps:get(<<"to_status">>, Remove)),
    Leave = permission_event(Events, <<"permission.member_leave">>, Dual),
    ?assertEqual(Dual, maps:get(<<"actor_user_id">>, Leave)),
    ?assertEqual(<<"removed">>, maps:get(<<"to_status">>, Leave)),
    assert_metadata_only(Events).

denial_leaves_no_change(State) ->
    #{org_id := Org, owner_user_id := Owner, m_child := Child} = maps:get(scope, State),
    %% Business denials are HTTP 200 with the error code in the body envelope.
    #{status := 200, json := #{<<"code">> := 403}} =
        raw_command(State, Child, Org, Child, <<"suspend">>),
    {ok, Mid} = organization_direct_conversation_audit:replay_org(Org, #{<<"size">> => 100}),
    %% The member without the right produced no permission-change event at all.
    ?assertEqual(
        [],
        [
            E
         || E <- Mid,
            maps:get(<<"action">>, E) =:= <<"permission.member_suspend">>,
            maps:get(<<"actor_user_id">>, maps:get(<<"detail">>, E), null) =:= Child
        ]
    ),
    Before = length(permission_events(Mid, <<"permission.member_suspend">>, Child)),
    ok = command(State, Owner, Org, Child, <<"suspend">>),
    {ok, After} = organization_direct_conversation_audit:replay_org(Org, #{<<"size">> => 100}),
    Suspends = permission_events(After, <<"permission.member_suspend">>, Child),
    ?assertEqual(Before + 1, length(Suspends)),
    %% Newest first: the owner's suspend is the latest change of Child.
    ?assertEqual(Owner, maps:get(<<"actor_user_id">>, maps:get(<<"detail">>, hd(Suspends)))),
    assert_metadata_only(After).

command(State, Actor, Org, Target, Action) ->
    #{status := Status, json := Json} = raw_command(State, Actor, Org, Target, Action),
    case {Status, Json} of
        {200, #{<<"code">> := 0}} ->
            ok;
        _ ->
            erlang:error({member_command_failed, Action, Status, Json})
    end.

raw_command(State, Actor, Org, Target, Action) ->
    Path = <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/members/",
        (integer_to_binary(Target))/binary,
        "/",
        Action/binary
    >>,
    ?HTTP:http(State, <<"POST">>, Path, #{headers => ?HTTP:bearer(Actor)}).

permission_events(Events, Action, Target) ->
    [
        E
     || E <- Events,
        maps:get(<<"action">>, E) =:= Action,
        maps:get(<<"target_user_id">>, maps:get(<<"detail">>, E), null) =:= Target
    ].

permission_event(Events, Action, Target) ->
    case permission_events(Events, Action, Target) of
        [Row | _] -> maps:get(<<"detail">>, Row);
        [] -> erlang:error({missing_permission_event, Action, Target})
    end.

assert_metadata_only(Events) ->
    AllText = iolist_to_binary([io_lib:format("~p", [E]) || E <- Events]),
    ?assertEqual(nomatch, binary:match(AllText, <<"secret">>)),
    [
        begin
            Detail = maps:get(<<"detail">>, E),
            ?assertEqual(false, maps:is_key(<<"text">>, Detail)),
            ?assertEqual(false, maps:is_key(<<"payload">>, Detail))
        end
     || E <- Events
    ],
    ok.

fence(_Tenant, {read, Key}, _Timeout) ->
    {ok, fence_state(Key), leader};
fence(_Tenant, {read_many, Keys}, _Timeout) ->
    {ok, {ok, maps:from_list([{Key, fence_state(Key)} || Key <- Keys])}, leader};
fence(_Tenant, {prepare, Key, Revision, <<>>}, _Timeout) ->
    true = ets:insert(?FENCE, {Key, {pending, Revision}}),
    {ok, ok, leader};
fence(_Tenant, {resolve, Key, Revision, Value}, _Timeout) ->
    case ets:lookup(?FENCE, Key) of
        [{_, {pending, Revision}}] ->
            true = ets:insert(?FENCE, {Key, {resolved, Revision, Value}}),
            {ok, ok, leader};
        [{_, {resolved, Revision, Value}}] ->
            {ok, ok, leader};
        _ ->
            {ok, {error, revision_fence_conflict}, leader}
    end;
fence(_Tenant, _Other, _Timeout) ->
    {ok, {error, invalid_revision_fence}, leader}.

fence_state(Key) ->
    case ets:lookup(?FENCE, Key) of
        [{_, State}] -> State;
        [] -> missing
    end.
