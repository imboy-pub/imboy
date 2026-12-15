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
