-module(organization_direct_conversation_message_action_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(HTTP, organization_directory_http_support).
-define(FENCE, orgdm_act_fence).
-define(ORG_DIRECT, <<"organization_direct">>).

action_http_test_() ->
    {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}}.

setup() ->
    State = ?HTTP:setup_all(),
    Previous = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"orgdm-act-test">>}),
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
        {"revoke/delete success, duplicate idempotency, history/unread and audit replay", fun() ->
            success_and_replay(State)
        end},
        {"denials fail closed, missing/invalid requests and personal row isolation", fun() ->
            denied_isolation(State)
        end}
    ].

success_and_replay(State) ->
    #{org_id := Org, m_root := Actor, m_child := Peer} = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    Msg1 = seed_message(State, Conv, Actor, Peer, 1, <<"org-act-1">>, 1),
    Msg2 = seed_message(State, Conv, Actor, Peer, 2, <<"org-act-2">>, 2),
    PersonalMsg = seed_personal(State, Actor, Peer, <<"org-act-personal">>),

    ?assertEqual(2, unread(State, Org, Peer, Conv)),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := R1}} =
        action_post(State, Org, Conv, <<"revoke">>, ?HTTP:bearer(Actor), #{<<"msg_id">> => Msg1}),
    ?assertEqual(false, maps:get(<<"duplicate">>, R1)),
    ?assertEqual(<<"revoke">>, maps:get(<<"action">>, R1)),
    ?assert(maps:is_key(<<"revoked_at">>, R1)),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := R2}} =
        action_post(State, Org, Conv, <<"revoke">>, ?HTTP:bearer(Actor), #{<<"msg_id">> => Msg1}),
    ?assertEqual(true, maps:get(<<"duplicate">>, R2)),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := D1}} =
        action_post(State, Org, Conv, <<"delete">>, ?HTTP:bearer(Actor), #{<<"msg_id">> => Msg2}),
    ?assertEqual(false, maps:get(<<"duplicate">>, D1)),
    ?assertEqual(<<"delete">>, maps:get(<<"action">>, D1)),
    ?assert(maps:is_key(<<"deleted_at">>, D1)),

    #{status := 200, json := #{<<"code">> := 0}} =
        action_post(State, Org, Conv, <<"delete">>, ?HTTP:bearer(Actor), #{<<"msg_id">> => Msg2}),

    %% History no longer returns revoked/deleted messages.
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Hist}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor)),
    Ids = [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Hist)],
    ?assertNot(lists:member(Msg1, Ids)),
    ?assertNot(lists:member(Msg2, Ids)),

    %% Peer unread dropped to 0; personal row with same shape remains.
    ?assertEqual(0, unread(State, Org, Peer, Conv)),
    ?assertEqual(1, personal_count(State, PersonalMsg)),
    %% Domain msg_c2c rows were deleted for the organization messages.
    ?assertEqual(0, c2c_domain_count(State, Msg1)),
    ?assertEqual(0, c2c_domain_count(State, Msg2)),

    %% Replay exposes actor/peer/time/action/result and never message bodies.
    {ok, Events} = organization_direct_conversation_audit:replay(Org, Conv, #{<<"size">> => 50}),
    Actions = [maps:get(<<"action">>, E) || E <- Events],
    ?assert(lists:member(<<"message.revoke">>, Actions)),
    ?assert(lists:member(<<"message.delete">>, Actions)),
    [DeleteEvent | _] = [
        E
     || E <- Events,
        maps:get(<<"action">>, E) =:= <<"message.delete">>,
        maps:get(<<"result">>, maps:get(<<"detail">>, E)) =:= <<"ok">>
    ],
    Detail = maps:get(<<"detail">>, DeleteEvent),
    ?assertEqual(Actor, maps:get(<<"actor_user_id">>, Detail)),
    ?assertEqual(Peer, maps:get(<<"peer_user_id">>, Detail)),
    ?assertEqual(Msg2, maps:get(<<"msg_id">>, Detail)),
    ?assert(is_integer(maps:get(<<"occurred_at_ms">>, Detail))),
    ?assertNotEqual(null, maps:get(<<"created_at">>, DeleteEvent)),
    ?assertEqual(false, maps:is_key(<<"text">>, Detail)),
    ?assertEqual(false, maps:is_key(<<"payload">>, Detail)),
    ok.

denied_isolation(State) ->
    #{
        org_id := Org,
        other_org_id := OtherOrg,
        m_root := Actor,
        m_child := Peer,
        m_suspended := Suspended
    } = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    %% fn_c2c_order_write_guard: a new message of this user pair must carry a
    %% sequence above the pair head (the first case seeded up to 99).
    Msg = seed_message(State, Conv, Actor, Peer, 100, <<"org-act-deny">>, 100),
    Body = #{<<"msg_id">> => Msg},

    ?assertMatch(
        #{status := 401},
        action_post(State, Org, Conv, <<"revoke">>, ?HTTP:device_headers(), Body)
    ),
    assert_denied(
        action_post(State, Org, Conv, <<"revoke">>, ?HTTP:bearer(Peer), Body),
        <<"message_action_forbidden">>
    ),
    assert_denied(
        action_post(State, Org, Conv, <<"delete">>, ?HTTP:bearer(Suspended), Body),
        <<"organization_boundary_violation">>
    ),
    assert_denied(
        action_post(State, OtherOrg, Conv, <<"revoke">>, ?HTTP:bearer(Actor), Body),
        <<"organization_boundary_violation">>
    ),
    ?assertMatch(
        #{status := 404},
        action_post(State, Org, Conv, <<"delete">>, ?HTTP:bearer(Actor), #{
            <<"msg_id">> => <<"missing-msg">>
        })
    ),
    ?assertMatch(
        #{status := 400},
        action_post(State, Org, Conv, <<"revoke">>, ?HTTP:bearer(Actor), #{})
    ),
    ?assertMatch(
        #{status := 400},
        action_post(State, Org, Conv, <<"revoke">>, ?HTTP:bearer(Actor), #{<<"msg_id">> => <<>>})
    ),
    %% The denied attempts must not have hidden the message.
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Hist}} =
        history_get(State, Org, Conv, ?HTTP:bearer(Actor)),
    ?assert(lists:member(Msg, [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"messages">>, Hist)])),
    {ok, Events} = organization_direct_conversation_audit:replay(Org, Conv, #{<<"size">> => 50}),
    Denied = [
        E
     || E <- Events,
        maps:get(<<"result">>, maps:get(<<"detail">>, E)) =:= <<"denied">>
    ],
    ?assertMatch([_ | _], Denied),
    ok.

seed_message(State, Conv, From, To, Seq, MsgId, IdSuffix) ->
    Id = elib_tsid:generate(msg_store) + IdSuffix,
    Key = conv_key(From, To),
    Now = elib_dt:now(),
    Sql = <<
        "INSERT INTO public.msg_store",
        "(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,group_id,",
        "e2ee,payload,created_at,server_ts,accepted_at,sender_did,",
        "conversation_kind,conversation_id)",
        " VALUES ($1,'c2c',$2,$3,$4,'text',$5,$6,NULL,NULL,$7,",
        "$8::text::timestamptz,$8::text::timestamptz,$8::text::timestamptz,'did-x',$9,$10)"
    >>,
    ok = ?HTTP:sql_exec(
        Sql,
        [Id, Key, Seq, MsgId, From, To, <<"{\"text\":\"secret\"}">>, Now, ?ORG_DIRECT, Conv]
    ),
    C2cId = elib_tsid:generate(msg_c2c) + IdSuffix,
    %% msg_c2c has no conv_key column; it mirrors the active formal row.
    Sql2 = <<
        "INSERT INTO public.msg_c2c",
        "(id,conv_seq,msg_id,msg_type,from_id,to_id,e2ee,payload,",
        "created_at,server_ts,accepted_at,sender_did,conversation_kind,conversation_id)",
        " VALUES ($1,$2,$3,'text',$4,$5,NULL,$6,",
        "$7::text::timestamptz,$7::text::timestamptz,$7::text::timestamptz,'did-x',$8,$9)"
    >>,
    ok = ?HTTP:sql_exec(
        Sql2,
        [C2cId, Seq, MsgId, From, To, <<"{\"text\":\"secret\"}">>, Now, ?ORG_DIRECT, Conv]
    ),
    MsgId.

seed_personal(State, From, To, MsgId) ->
    Id = elib_tsid:generate(msg_store),
    Key = conv_key(From, To),
    Now = elib_dt:now(),
    Sql = <<
        "INSERT INTO public.msg_store",
        "(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,group_id,",
        "e2ee,payload,created_at,server_ts,accepted_at,sender_did)",
        " VALUES ($1,'c2c',$2,99,$3,'text',$4,$5,NULL,NULL,$6,",
        "$7::text::timestamptz,$7::text::timestamptz,$7::text::timestamptz,'did-x')"
    >>,
    ok = ?HTTP:sql_exec(
        Sql, [Id, Key, MsgId, From, To, <<"{\"text\":\"personal\"}">>, Now]
    ),
    MsgId.

personal_count(State, MsgId) ->
    {ok, #{<<"count">> := N}} = elib_pg:one(
        <<"SELECT count(*) AS count FROM public.msg_store WHERE msg_id=$1 AND conversation_kind IS NULL">>,
        [MsgId]
    ),
    N.

c2c_domain_count(State, MsgId) ->
    {ok, #{<<"count">> := N}} = elib_pg:one(
        <<"SELECT count(*) AS count FROM public.msg_c2c WHERE msg_id=$1 AND conversation_kind='organization_direct'">>,
        [MsgId]
    ),
    N.

unread(State, Org, User, Conv) ->
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := #{<<"list">> := Rows}}} =
        list_get(State, Org, ?HTTP:bearer(User), <<>>),
    [Row] = [R || #{<<"id">> := Id} = R <- Rows, Id =:= Conv],
    maps:get(<<"unread_count">>, Row, missing).

create(State, Org, Actor, Peer) ->
    ?HTTP:http(
        State,
        <<"POST">>,
        <<"/api/v1/organizations/", (integer_to_binary(Org))/binary, "/direct-conversations">>,
        #{headers => ?HTTP:bearer(Actor), body => jsone:encode(#{<<"peer_user_id">> => Peer})}
    ).

list_get(State, Org, Headers, Qs) ->
    Path = <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/direct-conversations",
        Qs/binary
    >>,
    ?HTTP:http(State, <<"GET">>, Path, #{headers => Headers}).

history_get(State, Org, Conv, Headers) ->
    Path = <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/direct-conversations/",
        (integer_to_binary(Conv))/binary,
        "/messages?after_seq=0&limit=50"
    >>,
    ?HTTP:http(State, <<"GET">>, Path, #{headers => Headers}).

action_post(State, Org, Conv, Action, Headers, Body) ->
    Path = <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/direct-conversations/",
        (integer_to_binary(Conv))/binary,
        "/messages/",
        Action/binary
    >>,
    ?HTTP:http(
        State, <<"POST">>, Path, #{headers => Headers, body => jsone:encode(Body)}
    ).

created_id(#{status := 200, json := #{<<"code">> := 0, <<"payload">> := Payload}}, _Org, _Peer) ->
    Id = maps:get(<<"id">>, Payload),
    ?assert(is_integer(Id) andalso Id > 0),
    Id;
created_id(Unexpected, _Org, _Peer) ->
    error({unexpected_create_response, Unexpected}).

assert_denied(Response, Message) ->
    ?assertMatch(
        #{status := 403, json := #{<<"code">> := 403, <<"msg">> := Message}},
        Response
    ).

conv_key(A, B) ->
    iolist_to_binary([
        <<"c2c:">>,
        integer_to_binary(min(A, B)),
        <<":">>,
        integer_to_binary(max(A, B))
    ]).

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
