-module(organization_direct_conversation_history_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(HTTP, organization_directory_http_support).
-define(FENCE, orgdm_history_fence).
-define(ORG_DIRECT, <<"organization_direct">>).

history_http_test_() ->
    {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}}.

setup() ->
    State = ?HTTP:setup_all(),
    Previous = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"orgdm-history-test">>}),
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
        {"history returns only this organization conversation ordered and paged", fun() ->
            history_and_paging(State)
        end},
        {"history and search deny non-participants and malformed parameters", fun() ->
            denied_and_invalid(State)
        end},
        {"search covers plaintext only, pages by offset and excludes E2EE rows", fun() ->
            search_behavior(State)
        end},
        {"suspension removes access and resumption hides earlier messages", fun() ->
            suspension_visibility(State)
        end},
        {"workspace-guest-only member is denied like T21 eligibility", fun() ->
            guest_only_denied(State)
        end}
    ].

history_and_paging(State) ->
    #{org_id := Org, m_root := Actor, m_child := Peer} = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    #{org1 := Msg1, org2 := Msg2, e2ee := E2ee} = seed_messages(State, Conv, Actor, Peer),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Payload}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(Org, maps:get(<<"organization_id">>, Payload)),
    ?assertEqual(Conv, maps:get(<<"conversation_id">>, Payload)),
    ?assertEqual(false, maps:get(<<"has_more">>, Payload)),
    ?assertEqual(
        [Msg1, Msg2, E2ee],
        [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Payload)]
    ),
    ?assertEqual(
        [?ORG_DIRECT, ?ORG_DIRECT, ?ORG_DIRECT],
        [maps:get(<<"conversation_kind">>, M) || M <- maps:get(<<"messages">>, Payload)]
    ),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Page1}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?limit=1">>),
    ?assertEqual([Msg1], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Page1)]),
    ?assertEqual(true, maps:get(<<"has_more">>, Page1)),
    Next = maps:get(<<"next_seq">>, Page1),
    Qs = <<"?after_seq=", (integer_to_binary(Next))/binary, "&limit=1">>,
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Page2}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), Qs),
    ?assertEqual([Msg2], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Page2)]),
    ?assertEqual(true, maps:get(<<"has_more">>, Page2)),
    Next2 = maps:get(<<"next_seq">>, Page2),
    Qs2 = <<"?after_seq=", (integer_to_binary(Next2))/binary, "&limit=1">>,
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Page3}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), Qs2),
    ?assertEqual([E2ee], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Page3)]),
    ?assertEqual(false, maps:get(<<"has_more">>, Page3)),
    ok.

denied_and_invalid(State) ->
    #{
        org_id := Org,
        other_org_id := OtherOrg,
        m_root := Actor,
        m_dual := Peer,
        m_suspended := Suspended,
        other_member := Stranger
    } = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    _ = seed_messages(State, Conv, Actor, Peer),
    ?assertEqual(
        401, maps:get(status, history_get(State, Org, Conv, ?HTTP:device_headers(), <<>>))
    ),
    assert_denied(history_get(State, Org, Conv, ?HTTP:bearer(Suspended), <<>>)),
    assert_denied(history_get(State, Org, Conv, ?HTTP:bearer(Stranger), <<>>)),
    assert_denied(history_get(State, OtherOrg, Conv, ?HTTP:bearer(Actor), <<>>)),
    assert_denied(history_get(State, Org, Conv + 1, ?HTTP:bearer(Actor), <<>>)),
    assert_denied(search_get(State, Org, Conv, ?HTTP:bearer(Stranger), <<"?keyword=alpha">>)),
    ?assertMatch(
        #{status := 400},
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?after_seq=abc">>)
    ),
    ?assertMatch(
        #{status := 400},
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?limit=0">>)
    ),
    ?assertMatch(
        #{status := 400},
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?limit=101">>)
    ),
    ?assertMatch(
        #{status := 400},
        search_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"">>)
    ),
    ?assertMatch(
        #{status := 400},
        search_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?keyword=">>)
    ),
    ?assertEqual(
        401,
        maps:get(status, search_get(State, Org, Conv, ?HTTP:device_headers(), <<"?keyword=x">>))
    ),
    ok.

search_behavior(State) ->
    #{org_id := Org, m_root := Actor, m_search := Peer} = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    #{org1 := Msg1, org2 := Msg2} = seed_messages(State, Conv, Actor, Peer),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Found}} =
        search_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?keyword=alpha">>),
    ?assertEqual([Msg1], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Found)]),
    ?assertEqual(1, maps:get(<<"total">>, Found)),
    ?assertEqual(false, maps:get(<<"has_more">>, Found)),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Cipher}} =
        search_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?keyword=cipher">>),
    ?assertEqual([], maps:get(<<"messages">>, Cipher)),
    ?assertEqual(0, maps:get(<<"total">>, Cipher)),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Note}} =
        search_get(State, Org, Conv, ?HTTP:bearer(Actor), <<"?keyword=note&limit=1">>),
    ?assertEqual([Msg2], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Note)]),
    ?assertEqual(2, maps:get(<<"total">>, Note)),
    ?assertEqual(true, maps:get(<<"has_more">>, Note)),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Note2}} =
        search_get(
            State, Org, Conv, ?HTTP:bearer(Actor), <<"?keyword=note&limit=1&offset=1">>
        ),
    ?assertEqual([Msg1], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Note2)]),
    ?assertEqual(false, maps:get(<<"has_more">>, Note2)),
    ok.

suspension_visibility(State) ->
    #{org_id := Org, m_root := Actor, m_arch_only := Peer} = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    #{org1 := Msg1, org2 := Msg2, e2ee := E2ee} = seed_messages(State, Conv, Actor, Peer),
    ?assertMatch(
        #{status := 200},
        history_get(State, Org, Conv, ?HTTP:bearer(Peer), <<>>)
    ),
    change_status(Org, Peer, <<"suspended">>),
    assert_denied(history_get(State, Org, Conv, ?HTTP:bearer(Peer), <<>>)),
    assert_denied(search_get(State, Org, Conv, ?HTTP:bearer(Peer), <<"?keyword=alpha">>)),
    timer:sleep(10),
    change_status(Org, Peer, <<"active">>),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Hidden}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Peer), <<>>),
    ?assertEqual([], maps:get(<<"messages">>, Hidden)),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := SearchHidden}} =
        search_get(State, Org, Conv, ?HTTP:bearer(Peer), <<"?keyword=alpha">>),
    ?assertEqual([], maps:get(<<"messages">>, SearchHidden)),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := ActorStillSees}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(
        [Msg1, Msg2, E2ee],
        [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, ActorStillSees)]
    ),
    NewId = seed_one_message(State, Conv, Actor, Peer, 50, <<"alpha after resume">>),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Resumed}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Peer), <<>>),
    ?assertEqual(
        [NewId], [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Resumed)]
    ),
    ok.

guest_only_denied(State) ->
    #{org_id := Org, m_root := Actor, m_search := Member} = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Member), Org, Member),
    Ws = elib_tsid:generate(workspace),
    ok = ?HTTP:sql_exec(
        <<
            "INSERT INTO public.workspace(id,name,owner_id,status,organization_id,created_at,updated_at)",
            " VALUES ($1,'Synthetic guest workspace',$2,'active',$3,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
        >>,
        [Ws, Actor, Org]
    ),
    ok = ?HTTP:sql_exec(
        <<
            "INSERT INTO public.workspace_member(workspace_id,user_id,role,status,joined_at,created_at,updated_at)",
            " VALUES ($1,$2,'guest','active',CURRENT_TIMESTAMP,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
            " ON CONFLICT (workspace_id,user_id) DO NOTHING"
        >>,
        [Ws, Member]
    ),
    try
        assert_denied(history_get(State, Org, Conv, ?HTTP:bearer(Member), <<>>)),
        assert_denied(search_get(State, Org, Conv, ?HTTP:bearer(Member), <<"?keyword=alpha">>))
    after
        ok = ?HTTP:sql_exec(<<"DELETE FROM public.workspace_member WHERE workspace_id=$1">>, [
            Ws
        ]),
        ok = ?HTTP:sql_exec(<<"DELETE FROM public.workspace WHERE id=$1">>, [Ws])
    end,
    ok.

seed_messages(State, Conv, Actor, Peer) ->
    Key = conv_key(Actor, Peer),
    Msg1 = unique_id(<<"org-hist-1-">>),
    Msg2 = unique_id(<<"org-hist-2-">>),
    E2ee = unique_id(<<"org-hist-e2ee-">>),
    Personal = unique_id(<<"org-hist-personal-">>),
    Now = elib_dt:now(),
    ok = insert_store(
        State,
        Conv,
        Key,
        1,
        Msg1,
        Actor,
        Peer,
        ?ORG_DIRECT,
        <<"{\"text\":\"alpha secret note\"}">>,
        Now,
        null
    ),
    ok = insert_store(
        State,
        Conv,
        Key,
        2,
        Personal,
        Actor,
        Peer,
        null,
        <<"{\"text\":\"alpha personal note\"}">>,
        Now,
        null
    ),
    ok = insert_store(
        State,
        Conv,
        Key,
        3,
        Msg2,
        Peer,
        Actor,
        ?ORG_DIRECT,
        <<"{\"text\":\"beta note\"}">>,
        Now,
        null
    ),
    ok = insert_store(
        State,
        Conv,
        Key,
        4,
        E2ee,
        Actor,
        Peer,
        ?ORG_DIRECT,
        <<"cipher-alpha-raw">>,
        Now,
        <<"{\"e2ee\":true,\"e2ee_ver\":3,\"devices\":{\"d\":{\"ciphertext\":\"cipher\"}}}">>
    ),
    #{org1 => Msg1, org2 => Msg2, e2ee => E2ee, personal => Personal}.

seed_one_message(State, Conv, Actor, Peer, Seq, Text) ->
    MsgId = unique_id(<<"org-after-">>),
    Payload = jsone:encode(#{<<"text">> => Text}, [native_utf8]),
    ok = insert_store(
        State,
        Conv,
        conv_key(Actor, Peer),
        Seq,
        MsgId,
        Actor,
        Peer,
        ?ORG_DIRECT,
        Payload,
        elib_dt:now(),
        null
    ),
    MsgId.

unique_id(Prefix) ->
    <<Prefix/binary, (integer_to_binary(erlang:unique_integer([positive])))/binary>>.

insert_store(_State, Conv, Key, Seq, MsgId, From, To, Kind, Payload, Ts, E2EEJson) ->
    Id = elib_tsid:generate(msg_store),
    Sql = <<
        "INSERT INTO public.msg_store",
        "(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,group_id,",
        "e2ee,payload,created_at,server_ts,accepted_at,sender_did,",
        "conversation_kind,conversation_id)",
        " VALUES ($1,'c2c',$2,$3,$4,'text',$5,$6,NULL,$7::jsonb,$8,",
        "$9::text::timestamptz,$9::text::timestamptz,$9::text::timestamptz,'did-x',$10,$11)"
    >>,
    ConvId =
        case Kind of
            null -> null;
            _ -> Conv
        end,
    ?HTTP:sql_exec(Sql, [Id, Key, Seq, MsgId, From, To, E2EEJson, Payload, Ts, Kind, ConvId]).

conv_key(A, B) ->
    iolist_to_binary([
        <<"c2c:">>,
        integer_to_binary(min(A, B)),
        <<":">>,
        integer_to_binary(max(A, B))
    ]).

create(State, Org, Actor, Peer) ->
    OrgBin = integer_to_binary(Org),
    ?HTTP:http(
        State,
        <<"POST">>,
        <<"/api/v1/organizations/", OrgBin/binary, "/direct-conversations">>,
        #{
            headers => ?HTTP:bearer(Actor),
            body => jsone:encode(#{<<"peer_user_id">> => Peer})
        }
    ).

history_get(State, Org, Conv, Headers, Qs) ->
    Base = conversation_url(Org, Conv, <<"/messages">>),
    ?HTTP:http(State, <<Base/binary, Qs/binary>>, #{headers => Headers}).

search_get(State, Org, Conv, Headers, Qs) ->
    Base = conversation_url(Org, Conv, <<"/search">>),
    ?HTTP:http(State, <<Base/binary, Qs/binary>>, #{headers => Headers}).

conversation_url(Org, Conv, Suffix) ->
    <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/direct-conversations/",
        (integer_to_binary(Conv))/binary,
        Suffix/binary
    >>.

created_id(#{status := 200, json := #{<<"code">> := 0, <<"payload">> := Payload}}, _Org, _Peer) ->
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
