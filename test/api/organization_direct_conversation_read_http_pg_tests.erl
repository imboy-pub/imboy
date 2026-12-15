-module(organization_direct_conversation_read_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(HTTP, organization_directory_http_support).
-define(FENCE, orgdm_read_fence).
-define(ORG_DIRECT, <<"organization_direct">>).

read_http_test_() ->
    {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}}.

setup() ->
    State = ?HTTP:setup_all(),
    Previous = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"orgdm-read-test">>}),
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
        {"unread count, idempotent read and read-sync sync metadata", fun() ->
            read_and_unread(State)
        end},
        {"read endpoint denies non-members and rejects invalid targets", fun() ->
            denied_and_invalid(State)
        end},
        {"suspended member cannot mark read", fun() -> suspended_read_denied(State) end}
    ].

read_and_unread(State) ->
    #{org_id := Org, m_root := Actor, m_child := Peer} = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    #{to_actor1 := A1, to_actor2 := A2} = seed_messages(State, Conv, Actor, Peer),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := ListActor}} =
        list_get(State, Org, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(2, unread_for(ListActor, Conv)),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := ListPeer}} =
        list_get(State, Org, ?HTTP:bearer(Peer), <<>>),
    ?assertEqual(1, unread_for(ListPeer, Conv)),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := Read1}} =
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => [A1]}),
    ?assertEqual(Org, maps:get(<<"organization_id">>, Read1)),
    ?assertEqual(Conv, maps:get(<<"conversation_id">>, Read1)),
    ?assertEqual([A1], maps:get(<<"msg_ids">>, Read1)),
    ?assert(is_integer(maps:get(<<"read_at">>, Read1))),

    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := After1}} =
        list_get(State, Org, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(1, unread_for(After1, Conv)),

    %% Duplicate read is idempotent and never double counts.
    ?assertMatch(
        #{status := 200, json := #{<<"code">> := 0}},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => [A1]})
    ),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := After2}} =
        list_get(State, Org, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(1, unread_for(After2, Conv)),

    ?assertMatch(
        #{status := 200, json := #{<<"code">> := 0}},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => [A2]})
    ),
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := After3}} =
        list_get(State, Org, ?HTTP:bearer(Actor), <<>>),
    ?assertEqual(0, unread_for(After3, Conv)),
    %% Peer unread is isolated from Actor reads.
    #{status := 200, json := #{<<"code">> := 0, <<"payload">> := PeerAfter}} =
        list_get(State, Org, ?HTTP:bearer(Peer), <<>>),
    ?assertEqual(1, unread_for(PeerAfter, Conv)),

    %% Read sync rows contain only metadata and never message bodies.
    {ok, SyncRows} = elib_pg:query(
        <<
            "SELECT payload::text AS payload FROM public.msg_store_staging "
            "WHERE type='s2c' AND action='message_read_sync' AND to_id=$1"
        >>,
        [Actor]
    ),
    ?assert(length(SyncRows) >= 1),
    [Payload | _] = [
        jsone:decode(maps:get(<<"payload">>, R), [{object_format, map}])
     || R <- SyncRows
    ],
    ?assertEqual(Org, maps:get(<<"organization_id">>, Payload)),
    ?assertEqual(Conv, maps:get(<<"conversation_id">>, Payload)),
    ?assertEqual(?ORG_DIRECT, maps:get(<<"conversation_kind">>, Payload)),
    ?assertEqual(true, maps:is_key(<<"msg_ids">>, Payload)),
    ?assertEqual(false, maps:is_key(<<"text">>, Payload)),
    ?assertEqual(false, maps:is_key(<<"payload">>, Payload)),
    {ok, PeerSyncRows} = elib_pg:query(
        <<
            "SELECT payload::text AS payload FROM public.msg_store_staging "
            "WHERE type='s2c' AND action='message_read_sync' AND to_id=$1"
        >>,
        [Peer]
    ),
    ?assertEqual([], PeerSyncRows),
    ok.

denied_and_invalid(State) ->
    #{
        org_id := Org,
        other_org_id := OtherOrg,
        m_root := Actor,
        m_search := Peer,
        m_suspended := Suspended,
        other_member := Stranger
    } = maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    #{to_actor1 := A1, from_actor := P1} = seed_messages(State, Conv, Actor, Peer),
    Body = #{<<"msg_ids">> => [A1]},
    ?assertEqual(
        401,
        maps:get(status, read_post(State, Org, Conv, ?HTTP:device_headers(), Body))
    ),
    assert_denied(read_post(State, Org, Conv, ?HTTP:bearer(Suspended), Body)),
    assert_denied(read_post(State, Org, Conv, ?HTTP:bearer(Stranger), Body)),
    assert_denied(read_post(State, OtherOrg, Conv, ?HTTP:bearer(Actor), Body)),
    assert_denied(read_post(State, Org, Conv + 1, ?HTTP:bearer(Actor), Body)),
    %% Message addressed to Peer cannot be marked read by Actor.
    ?assertMatch(
        #{status := 400},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => [P1]})
    ),
    ?assertMatch(
        #{status := 400},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => [<<"absent">>]})
    ),
    ?assertMatch(
        #{status := 400},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{})
    ),
    ?assertMatch(
        #{status := 400},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => []})
    ),
    ?assertMatch(
        #{status := 400},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{<<"msg_ids">> => [<<>>]})
    ),
    ?assertMatch(
        #{status := 400},
        read_post(State, Org, Conv, ?HTTP:bearer(Actor), #{
            <<"msg_ids">> => [integer_to_binary(N) || N <- lists:seq(1, 65)]
        })
    ),
    ok.

suspended_read_denied(State) ->
    #{org_id := Org, m_root := Actor, m_arch_only := Peer, m_suspended := Suspended} =
        maps:get(scope, State),
    Conv = created_id(create(State, Org, Actor, Peer), Org, Peer),
    #{to_actor1 := A1} = seed_messages(State, Conv, Actor, Peer),
    assert_denied(
        read_post(State, Org, Conv, ?HTTP:bearer(Suspended), #{<<"msg_ids">> => [A1]})
    ),
    ok.

seed_messages(State, Conv, Actor, Peer) ->
    Key = conv_key(Actor, Peer),
    ToActor1 = unique_id(<<"org-read-1-">>),
    ToActor2 = unique_id(<<"org-read-2-">>),
    FromActor = unique_id(<<"org-read-3-">>),
    Personal = unique_id(<<"org-read-personal-">>),
    Now = elib_dt:now(),
    ok = insert_store(
        State,
        Conv,
        Key,
        1,
        ToActor1,
        Peer,
        Actor,
        ?ORG_DIRECT,
        <<"{\"text\":\"incoming one\"}">>,
        Now
    ),
    ok = insert_store(
        State,
        Conv,
        Key,
        2,
        ToActor2,
        Peer,
        Actor,
        ?ORG_DIRECT,
        <<"{\"text\":\"incoming two\"}">>,
        Now
    ),
    ok = insert_store(
        State,
        Conv,
        Key,
        3,
        FromActor,
        Actor,
        Peer,
        ?ORG_DIRECT,
        <<"{\"text\":\"outgoing\"}">>,
        Now
    ),
    ok = insert_store(
        State,
        Conv,
        Key,
        4,
        Personal,
        Peer,
        Actor,
        null,
        <<"{\"text\":\"personal noise\"}">>,
        Now
    ),
    #{
        to_actor1 => ToActor1,
        to_actor2 => ToActor2,
        from_actor => FromActor,
        personal => Personal
    }.

insert_store(_State, Conv, Key, Seq, MsgId, From, To, Kind, Payload, Ts) ->
    Id = elib_tsid:generate(msg_store),
    Sql = <<
        "INSERT INTO public.msg_store",
        "(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,group_id,",
        "e2ee,payload,created_at,server_ts,accepted_at,sender_did,",
        "conversation_kind,conversation_id)",
        " VALUES ($1,'c2c',$2,$3,$4,'text',$5,$6,NULL,NULL,$7,",
        "$8::text::timestamptz,$8::text::timestamptz,$8::text::timestamptz,'did-x',$9,$10)"
    >>,
    ConvId =
        case Kind of
            null -> null;
            _ -> Conv
        end,
    ?HTTP:sql_exec(Sql, [Id, Key, Seq, MsgId, From, To, Payload, Ts, Kind, ConvId]).

unique_id(Prefix) ->
    <<Prefix/binary, (integer_to_binary(erlang:unique_integer([positive])))/binary>>.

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

list_get(State, Org, Headers, Qs) ->
    Path = <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/direct-conversations",
        Qs/binary
    >>,
    ?HTTP:http(State, <<"GET">>, Path, #{headers => Headers}).

read_post(State, Org, Conv, Headers, Body) ->
    Path = conversation_url(Org, Conv, <<"/read">>),
    ?HTTP:http(
        State,
        <<"POST">>,
        Path,
        #{
            headers => Headers,
            body => jsone:encode(Body)
        }
    ).

conversation_url(Org, Conv, Suffix) ->
    <<
        "/api/v1/organizations/",
        (integer_to_binary(Org))/binary,
        "/direct-conversations/",
        (integer_to_binary(Conv))/binary,
        Suffix/binary
    >>.

unread_for(#{<<"list">> := Rows}, Conv) ->
    [Row] = [R || #{<<"id">> := Id} = R <- Rows, Id =:= Conv],
    maps:get(<<"unread_count">>, Row, missing).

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
