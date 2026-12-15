-module(organization_direct_conversation_access_pg_tests).
-moduledoc """
Organization direct conversation membership gate against a real PostgreSQL.

The Journal fence is an in-memory double with the machine's transitions. The
membership mutation under test is the application's own shape: the fence is
prepared inside the transaction that changes the row.
""".

-include_lib("eunit/include/eunit.hrl").

-define(HTTP, organization_directory_http_support).
-define(ACCESS, organization_direct_conversation_access_ds).
-define(FENCE, orgdm_access_fence).

access_test_() ->
    {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}}.

setup() ->
    State = ?HTTP:setup_all(),
    Previous = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"orgdm-access-test">>}),
    ?FENCE = ets:new(?FENCE, [named_table, public, ordered_set]),
    {module, _} = code:ensure_loaded(imboy_journal),
    ok = meck:new(imboy_journal, [non_strict, passthrough, no_link]),
    ok = meck:expect(imboy_journal, revision_fence, 3, fun fence/3),
    State#{previous_tenant => Previous}.

cleanup(State) ->
    catch meck:unload(imboy_journal),
    catch ets:delete(?FENCE),
    case maps:get(previous_tenant, State) of
        {ok, Value} ->
            application:set_env(imboy, journal_lease_tenant, Value);
        undefined ->
            application:unset_env(imboy, journal_lease_tenant)
    end,
    ?HTTP:teardown_all(State).

cases(State) ->
    Scope = maps:get(scope, State),
    [
        {"a member without a fence is read from the authoritative row", fun() ->
            initialization(Scope)
        end},
        {"a stranger and an already suspended member hold no rights", fun() ->
            no_rights(Scope)
        end},
        {"a pending fence left by a rolled-back mutation is settled by the next check", fun() ->
            rolled_back(Scope)
        end},
        {"suspension takes the rights at commit and resumption does not reach back", fun() ->
            suspend_and_resume(Scope)
        end},
        {"a warmed eligibility cache cannot outlive its member revision", fun() ->
            revision_scoped_eligibility(Scope)
        end},
        {"an archived organization refuses", fun() -> archived(Scope) end},
        {"the visibility start follows membership writes from any path", fun() ->
            visibility_trigger(Scope)
        end}
    ].

initialization(#{org_id := Org, owner_user_id := Owner, m_root := Member}) ->
    [] = ets:tab2list(?FENCE),
    {ok, #{role := <<"owner">>, revision := Revision, visible_since := {since, _}}} =
        ?ACCESS:member(Org, Owner),
    ?assertMatch(
        [{_, {resolved, Revision, <<"owner">>}}], ets:lookup(?FENCE, member_key(Org, Owner))
    ),
    ?assertMatch({ok, #{role := <<"member">>}}, ?ACCESS:member(Org, Member)).

no_rights(#{
    org_id := Org,
    m_root := Member,
    m_suspended := Suspended,
    m_removed := Removed,
    other_member := Stranger
}) ->
    ?assertEqual({error, revoked}, ?ACCESS:member(Org, Stranger)),
    ?assertMatch(
        [{_, {resolved, _, <<"inactive">>}}], ets:lookup(?FENCE, member_key(Org, Stranger))
    ),
    ?assertEqual({error, revoked}, ?ACCESS:member(Org, Suspended)),
    ?assertEqual({error, revoked}, ?ACCESS:admit(Org, Member, Stranger)),
    ?assertEqual({error, revoked}, ?ACCESS:admit(Org, Member, Suspended)),
    ?assertEqual({error, revoked}, ?ACCESS:deliver(Org, Suspended, now_ms())),
    ?assertEqual({error, revoked}, ?ACCESS:member(Org, Removed)),
    ?assertMatch(
        [{_, {resolved, _, <<"inactive">>}}], ets:lookup(?FENCE, member_key(Org, Removed))
    ).

rolled_back(#{org_id := Org, m_arch_only := Member}) ->
    _ = elib_pg:with_tx(fun(Conn) ->
        _ = journal_revision_guard:prepare_tx(Conn, member_key(Org, Member), snapshot(Org, Member)),
        elib_pg:abort(Conn, {abort_tx, rolled_back_by_test})
    end),
    ?assertMatch([{_, {pending, _}}], ets:lookup(?FENCE, member_key(Org, Member))),
    %% The row never changed, so the settled fence says so.
    ?assertMatch({ok, #{role := <<"member">>}}, ?ACCESS:member(Org, Member)),
    ?assertMatch([{_, {resolved, _, <<"member">>}}], ets:lookup(?FENCE, member_key(Org, Member))).

suspend_and_resume(#{org_id := Org, m_root := Peer, m_child := Member}) ->
    ?assertMatch({ok, _}, ?ACCESS:admit(Org, Peer, Member)),
    change_status(Org, Member, <<"suspended">>),
    While = now_ms(),
    ?assertEqual({error, revoked}, ?ACCESS:member(Org, Member)),
    ?assertEqual({error, revoked}, ?ACCESS:admit(Org, Peer, Member)),
    ?assertEqual({error, revoked}, ?ACCESS:deliver(Org, Member, While + 1)),
    change_status(Org, Member, <<"active">>),
    %% Rights are back; what was accepted while they were gone is not shown.
    ?assertEqual({error, not_visible}, ?ACCESS:deliver(Org, Member, While)),
    ?assertMatch(
        {ok, #{visible_since := {since, Since}}} when Since > While,
        ?ACCESS:member(Org, Member)
    ),
    ?assertEqual(ok, ?ACCESS:deliver(Org, Member, now_ms())),
    ?assertMatch({ok, _}, ?ACCESS:admit(Org, Peer, Member)).

%% Regression for the live send path: a member whose eligibility was already
%% cached positive (like a live org_dm sender) must lose the send right the
%% moment the suspension rotates the member revision fence.
revision_scoped_eligibility(#{org_id := Org, m_root := Peer, m_child := Member}) ->
    %% Warm the positive eligibility cache exactly like a live sender holds it.
    ?assertMatch({ok, _}, ?ACCESS:member(Org, Member)),
    ?assertMatch({ok, _}, ?ACCESS:admit(Org, Peer, Member)),
    change_status(Org, Member, <<"suspended">>),
    ?assertEqual({error, revoked}, ?ACCESS:member(Org, Member)),
    ?assertEqual({error, revoked}, ?ACCESS:admit(Org, Peer, Member)),
    ?assertEqual({error, revoked}, ?ACCESS:deliver(Org, Member, now_ms())),
    change_status(Org, Member, <<"active">>),
    ?assertMatch({ok, _}, ?ACCESS:member(Org, Member)),
    ?assertMatch({ok, _}, ?ACCESS:admit(Org, Peer, Member)).

archived(#{archived_org_id := Org, owner_user_id := Owner}) ->
    ?assertEqual({error, organization_inactive}, ?ACCESS:deliver(Org, Owner, now_ms() + 1)),
    ?assertMatch(
        [{_, {resolved, _, <<"inactive">>}}],
        ets:lookup(?FENCE, <<"organization-lifecycle:", (integer_to_binary(Org))/binary>>)
    ).

visibility_trigger(#{other_org_id := Org, m_search := Member}) ->
    ok = ?HTTP:sql_exec(
        <<"INSERT INTO public.organization_member(organization_id,user_id,role) VALUES ($1,$2,'member')">>,
        [Org, Member]
    ),
    Inserted = since_ms(Org, Member),
    ?assert(is_integer(Inserted) andalso Inserted =< now_ms() + 5),
    %% A role change alone keeps the start.
    Start = Inserted,
    ok = ?HTTP:sql_exec(
        <<"UPDATE public.organization_member SET role='admin' WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Member]
    ),
    ?assertEqual(Start, since_ms(Org, Member)),
    ok = ?HTTP:sql_exec(
        <<"UPDATE public.organization_member SET status='removed' WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Member]
    ),
    ?assertEqual(never, since_ms(Org, Member)),
    ok = ?HTTP:sql_exec(
        <<"DELETE FROM public.organization_member WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Member]
    ),
    ?assertEqual(never, since_ms(Org, Member)).

%% The application path: the fence is prepared inside the transaction that
%% changes the row, so the Journal holds `pending` before anything is visible.
change_status(Org, Member, Status) ->
    ?assertEqual(
        changed,
        elib_pg:with_tx(fun(Conn) ->
            _ = journal_revision_guard:prepare_tx(
                Conn, member_key(Org, Member), snapshot(Org, Member)
            ),
            {ok, _} = elib_pg:query(
                Conn,
                <<"UPDATE public.organization_member SET status=$3 WHERE organization_id=$1 AND user_id=$2">>,
                [Org, Member, Status]
            ),
            changed
        end)
    ).

snapshot(Org, Member) ->
    fun(Conn) ->
        case organization_member_repo:find_active_tx(Conn, Org, Member, <<"role">>) of
            {ok, #{<<"role">> := Role}} -> {ok, Role};
            {error, not_found} -> {ok, <<"inactive">>}
        end
    end.

member_key(Org, Member) ->
    <<"organization-member:", (integer_to_binary(Org))/binary, $:,
        (integer_to_binary(Member))/binary>>.

%% `never` for infinity, otherwise milliseconds since the epoch.
since_ms(Org, Member) ->
    {ok, [Row]} =
        elib_pg:query(
            <<
                "SELECT visible_since = 'infinity'::timestamptz AS blocked,",
                " visible_since = '-infinity'::timestamptz AS unbounded,",
                " CASE WHEN visible_since IN ('infinity'::timestamptz,'-infinity'::timestamptz)",
                " THEN NULL ELSE floor(extract(epoch FROM visible_since)*1000)::bigint END AS since_ms",
                " FROM public.organization_direct_conversation_visibility",
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [Org, Member]
        ),
    #{<<"blocked">> := Blocked, <<"unbounded">> := Unbounded, <<"since_ms">> := SinceMs} = Row,
    case {Blocked, Unbounded} of
        {true, _} -> never;
        {_, true} -> unbounded;
        _ -> SinceMs
    end.

now_ms() ->
    os:system_time(millisecond).

%% In-memory double of the Journal revision fence (prepare / resolve / read).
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
