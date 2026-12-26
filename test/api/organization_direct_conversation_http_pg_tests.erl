-module(organization_direct_conversation_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(HTTP, organization_directory_http_support).

direct_conversation_http_test_() ->
    {timeout, 900, {setup, fun ?HTTP:setup_all/0, fun ?HTTP:teardown_all/1, fun cases/1}}.

cases(State) ->
    [
        {"organizations without workspaces can create independent conversations", fun() ->
            independent_organizations(State)
        end},
        {"ordinary Humans in different workspaces share one conversation under concurrency",
            fun() -> concurrent_create(State) end},
        {"outside organization, suspended, removed and non-Human denied", fun() ->
            invalid_membership(State)
        end},
        {"a member who is only a workspace guest is denied, a mixed-role member is not", fun() ->
            workspace_guest(State)
        end},
        {"listing returns only the caller's conversations with peer identity and pages by cursor",
            fun() ->
                listing(State)
            end},
        {"listing needs an eligible member and well-formed parameters", fun() ->
            listing_denied(State)
        end},
        {"missing organization and inaccessible organization have the same response", fun() ->
            hidden_organization(State)
        end},
        {"creation requires authentication and two distinct users", fun() ->
            protocol_errors(State)
        end}
    ].

independent_organizations(State) ->
    #{org_id := Org, other_org_id := OtherOrg, m_arch_only := First, m_search := Second} =
        maps:get(scope, State),
    0 = ?HTTP:one(<<"SELECT count(*) FROM public.workspace WHERE organization_id=$1">>, [Org]),
    0 = ?HTTP:one(<<"SELECT count(*) FROM public.workspace WHERE organization_id=$1">>, [OtherOrg]),
    ok = ?HTTP:sql_exec(
        <<"INSERT INTO public.organization_member(organization_id,user_id) VALUES ($1,$2),($1,$3)">>,
        [OtherOrg, First, Second]
    ),
    Id = created_id(create(State, Org, First, Second), Org, Second),
    OtherId = created_id(create(State, OtherOrg, First, Second), OtherOrg, Second),
    ?assertNotEqual(Id, OtherId),
    ?assertEqual(0, ?HTTP:one(<<"SELECT count(*) FROM public.user_friend">>, [])),
    ?assertEqual(0, ?HTTP:one(<<"SELECT count(*) FROM public.msg_c2c">>, [])).

concurrent_create(State) ->
    #{org_id := Org, m_root := First, m_child := Second} = maps:get(scope, State),
    seed_workspace(Org, First, First, <<"member">>),
    seed_workspace(Org, Second, Second, <<"member">>),
    Parent = self(),
    Start = make_ref(),
    Workers = [
        spawn_monitor(fun() ->
            receive
                Start -> Parent ! {Start, Actor, create(State, Org, Actor, Peer)}
            end
        end)
     || {Actor, Peer} <- [{First, Second}, {Second, First}]
    ],
    lists:foreach(fun({Pid, _}) -> Pid ! Start end, Workers),
    FirstId = created_id(receive_result(Start, First), Org, Second),
    ?assertEqual(FirstId, created_id(receive_result(Start, Second), Org, First)),
    ?assertEqual(FirstId, created_id(create(State, Org, First, Second), Org, Second)),
    ?assertEqual(
        1,
        ?HTTP:one(
            <<"SELECT count(*) FROM public.organization_direct_conversation WHERE id=$1">>, [
                FirstId
            ]
        )
    ).

invalid_membership(State) ->
    Scope = maps:get(scope, State),
    #{org_id := Org, m_root := Actor, other_member := Guest} = Scope,
    seed_workspace(Org, Actor, Guest, <<"guest">>),
    Agent = maps:get(m_arch_only, Scope),
    ok = ?HTTP:sql_exec(<<"UPDATE public.\"user\" SET account_type=1 WHERE id=$1">>, [Agent]),
    Count = conversation_count(Org),
    lists:foreach(
        fun(Peer) ->
            assert_denied(create(State, Org, Actor, Peer)),
            assert_denied(create(State, Org, Peer, Actor))
        end,
        [Guest, maps:get(m_suspended, Scope), maps:get(m_removed, Scope), Agent]
    ),
    ?assertEqual(Count, conversation_count(Org)).

workspace_guest(State) ->
    #{org_id := Org, m_root := Actor, m_search := Member} = maps:get(scope, State),
    %% No workspace membership at all: an ordinary member stays eligible.
    Id = created_id(create(State, Org, Actor, Member), Org, Member),
    Count = conversation_count(Org),
    GuestWs = empty_workspace(Org, Actor),
    MemberWs = empty_workspace(Org, Actor),
    try
        add_member(GuestWs, Member, <<"guest">>),
        assert_denied(create(State, Org, Actor, Member)),
        assert_denied(create(State, Org, Member, Actor)),
        ?assertEqual(Count, conversation_count(Org)),
        %% Guest in one workspace, an ordinary member in another.
        add_member(MemberWs, Member, <<"member">>),
        ?assertEqual(Id, created_id(create(State, Org, Member, Actor), Org, Actor))
    after
        lists:foreach(fun remove_workspace/1, [GuestWs, MemberWs])
    end.

listing(State) ->
    #{org_id := Org, m_root := Actor, m_child := First, m_search := Second} = maps:get(
        scope, State
    ),
    %% A conversation between two other colleagues stays out of the caller's list.
    OtherId = created_id(create(State, Org, First, Second), Org, Second),
    IdFirst = created_id(create(State, Org, Actor, First), Org, First),
    IdSecond = created_id(create(State, Org, Actor, Second), Org, Second),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Mine}} =
        get(State, Org, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(
        lists:sort([IdFirst, IdSecond]),
        lists:sort([Id || #{<<"id">> := Id} <- maps:get(<<"list">>, Mine)])
    ),
    ?assertEqual(false, maps:get(<<"has_more">>, Mine)),
    [Row] = [R || #{<<"id">> := Id} = R <- maps:get(<<"list">>, Mine), Id =:= IdFirst],
    ?assertMatch(
        #{
            <<"organization_id">> := Org,
            <<"peer_user_id">> := First,
            <<"peer_nickname">> := <<"orgdir-child">>,
            <<"peer_avatar">> := <<>>
        },
        Row
    ),
    %% Keyset paging shows every conversation exactly once.
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Page1}} =
        get(State, Org, ?HTTP:bearer(First), <<"?limit=1">>),
    [Row1] = maps:get(<<"list">>, Page1),
    ?assertEqual(true, maps:get(<<"has_more">>, Page1)),
    ?assertEqual(maps:get(<<"id">>, Row1), maps:get(<<"cursor">>, Page1)),
    Qs = <<"?limit=1&cursor=", (integer_to_binary(maps:get(<<"id">>, Row1)))/binary>>,
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Page2}} =
        get(State, Org, ?HTTP:bearer(First), Qs),
    [Row2] = maps:get(<<"list">>, Page2),
    ?assertEqual(false, maps:get(<<"has_more">>, Page2)),
    ?assertEqual(
        lists:sort([IdFirst, OtherId]),
        lists:sort([maps:get(<<"id">>, Row1), maps:get(<<"id">>, Row2)])
    ).

listing_denied(State) ->
    #{
        org_id := Org,
        other_org_id := OtherOrg,
        m_root := Member,
        other_member := Stranger,
        m_suspended := Suspended
    } =
        maps:get(scope, State),
    ?assertEqual(401, maps:get(status, get(State, Org, ?HTTP:device_headers(), <<>>))),
    assert_denied(get(State, Org, ?HTTP:bearer(Stranger), <<>>)),
    assert_denied(get(State, Org, ?HTTP:bearer(Suspended), <<"?limit=1">>)),
    %% A member of this organization gets the same answer for another
    %% organization and for an unknown one.
    MissingOrg = elib_tsid:generate(organization),
    assert_denied(get(State, OtherOrg, ?HTTP:bearer(Member), <<>>)),
    assert_denied(get(State, MissingOrg, ?HTTP:bearer(Member), <<>>)),
    ?assertMatch(#{status := 400}, get(State, Org, ?HTTP:bearer(Member), <<"?cursor=abc">>)),
    ?assertMatch(#{status := 400}, get(State, Org, ?HTTP:bearer(Member), <<"?cursor=-5">>)),
    ?assertMatch(#{status := 400}, get(State, Org, ?HTTP:bearer(Member), <<"?limit=abc">>)).

hidden_organization(State) ->
    #{org_id := Org, m_root := Peer, other_member := Other} = maps:get(scope, State),
    MissingOrg = elib_tsid:generate(organization),
    Denied = create(State, Org, Other, Peer),
    Missing = create(State, MissingOrg, Other, Peer),
    assert_denied(Denied),
    assert_denied(Missing),
    ?assertEqual(
        maps:remove(<<"sv_ts">>, maps:get(json, Denied)),
        maps:remove(<<"sv_ts">>, maps:get(json, Missing))
    ).

protocol_errors(State) ->
    #{org_id := Org, m_root := Actor, m_child := Peer} = maps:get(scope, State),
    Before = conversation_count(Org),
    NoJwt = post(State, Org, ?HTTP:device_headers(), Peer),
    ?assertEqual(401, maps:get(status, NoJwt)),
    ?assertMatch(#{status := 400}, create(State, Org, Actor, Actor)),
    ?assertMatch(#{status := 400}, create(State, Org, Actor, 0)),
    ?assertEqual(Before, conversation_count(Org)).

receive_result(Start, Actor) ->
    receive
        {Start, Actor, Result} -> Result;
        {'DOWN', _Ref, process, _Pid, Reason} when Reason =/= normal -> error(Reason)
    after 20000 ->
        error({request_timed_out, Actor})
    end.

created_id(#{status := 200, json := #{<<"code">> := 0, <<"payload">> := Payload}}, Org, Peer) ->
    ?assertMatch(#{<<"organization_id">> := Org, <<"peer_user_id">> := Peer}, Payload),
    Id = maps:get(<<"id">>, Payload),
    ?assert(is_integer(Id) andalso Id > 0),
    Id;
created_id(Unexpected, _Org, _Peer) ->
    error({unexpected_create_response, Unexpected}).

assert_denied(Response) ->
    ?assertMatch(
        #{
            status := 403,
            json := #{<<"code">> := 403, <<"msg">> := <<"organization_boundary_violation">>}
        },
        Response
    ).

create(State, Org, Actor, Peer) ->
    post(State, Org, ?HTTP:bearer(Actor), Peer).

post(State, Org, Headers, Peer) ->
    OrgBin = integer_to_binary(Org),
    ?HTTP:http(
        State, <<"POST">>, <<"/api/v1/organizations/", OrgBin/binary, "/direct-conversations">>, #{
            headers => Headers, body => jsone:encode(#{<<"peer_user_id">> => Peer})
        }
    ).

get(State, Org, Headers, Qs) ->
    OrgBin = integer_to_binary(Org),
    ?HTTP:http(
        State,
        <<"/api/v1/organizations/", OrgBin/binary, "/direct-conversations", Qs/binary>>,
        #{headers => Headers}
    ).

conversation_count(Org) ->
    ?HTTP:one(
        <<"SELECT count(*) FROM public.organization_direct_conversation WHERE organization_id=$1">>,
        [Org]
    ).

seed_workspace(Org, Owner, Member, Role) ->
    add_member(empty_workspace(Org, Owner), Member, Role).

empty_workspace(Org, Owner) ->
    Workspace = elib_tsid:generate(workspace),
    ok = ?HTTP:sql_exec(
        <<
            "INSERT INTO public.workspace(id,name,owner_id,status,organization_id,created_at,updated_at)"
            " VALUES ($1,'Synthetic DM workspace',$2,'active',$3,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
        >>,
        [Workspace, Owner, Org]
    ),
    Workspace.

add_member(Workspace, Member, Role) ->
    ok = ?HTTP:sql_exec(
        <<
            "INSERT INTO public.workspace_member(workspace_id,user_id,role,status,joined_at,created_at,updated_at)"
            " VALUES ($1,$2,$3,'active',CURRENT_TIMESTAMP,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
            " ON CONFLICT (workspace_id,user_id) DO NOTHING"
        >>,
        [Workspace, Member, Role]
    ).

remove_workspace(Workspace) ->
    ok = ?HTTP:sql_exec(<<"DELETE FROM public.workspace_member WHERE workspace_id=$1">>, [Workspace]),
    ok = ?HTTP:sql_exec(<<"DELETE FROM public.workspace WHERE id=$1">>, [Workspace]).
