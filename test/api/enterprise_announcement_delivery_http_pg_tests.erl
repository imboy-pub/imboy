-module(enterprise_announcement_delivery_http_pg_tests).

-export([coverage/1]).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(G, enterprise_announcement_group_http_pg_tests).

announcement_delivery_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun cleanup/1, fun(State) ->
            {inorder, [
                {"system delivers each authorized target once and records its receipt", fun() ->
                    delivery(State)
                end},
                {"group target sends a committed online frame once", fun() ->
                    online_group_delivery(State)
                end},
                {"sealed authority policy rejection is non-retryable and never reopens its claim",
                    fun() ->
                        sealed_policy_rejection(State)
                    end}
            ]}
        end}}.

cleanup(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

coverage(#{port := Port}) ->
    Path = <<"/api/internal/v1/announcements/t19-contract">>,
    #{status := 401} = ?H:http(Port, <<"POST">>, Path, <<"{}">>, #{}),
    #{status := 401} = ?H:http(Port, <<"GET">>, Path, <<>>, #{}),
    ok.

delivery(#{conn := C} = State) ->
    Org = ?H:fixture(org_a, State),
    Group = ?H:fixture(grp_human, State),
    Channel = ?H:fixture(chn_a1, State),
    Reader = ?H:fixture(h_a1, State),
    ok = ?H:sql_exec(
        C,
        <<
            "INSERT INTO group_member_generation (group_id,user_id,generation_no,start_seq)"
            " VALUES($1,$2,1,1) ON CONFLICT DO NOTHING"
        >>,
        [Group, Reader]
    ),

    {System, Credential} = ?G:source(C, Org, <<"t19-announcement-system">>),
    Path = <<"/api/internal/v1/announcements/t19-batch">>,
    Base = #{
        <<"title">> => <<"Release notice">>,
        <<"body">> => <<"Review the announcement in OA">>,
        <<"url">> => <<"https://oa.example.test/release">>,
        <<"important">> => true
    },
    GroupTarget = target(<<"group">>, Group),
    ChannelTarget = target(<<"channel">>, Channel),
    OrgTarget = target(<<"organization">>, Org),
    Params = Base#{<<"targets">> => [GroupTarget, ChannelTarget, OrgTarget]},
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, System, Org, [{group, Group}, {organization, Org}]
    ),
    [GroupRow, DeniedChannel, OrgRow] = send(State, Credential, Path, Params, <<"first">>),
    #{<<"state">> := <<"succeeded">>, <<"message_id">> := GroupId} = GroupRow,
    #{<<"state">> := <<"failed">>, <<"failure_code">> := <<"organization_boundary_violation">>} =
        DeniedChannel,
    #{<<"state">> := <<"succeeded">>, <<"message_id">> := MessageId} = OrgRow,
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, System, Org, [{group, Group}, {organization, Org}, {channel, Channel}]
    ),
    ChannelOnly = Base#{<<"targets">> => [ChannelTarget]},
    [#{<<"state">> := <<"succeeded">>, <<"message_id">> := ChannelId}] =
        send(State, Credential, Path, ChannelOnly, <<"retry-only">>),
    [
        #{<<"message_id">> := GroupId},
        #{<<"message_id">> := ChannelId},
        #{<<"message_id">> := MessageId}
    ] =
        send(State, Credential, Path, Params, <<"same-body">>),
    [#{<<"state">> := <<"conflict">>}] = send(
        State, Credential, Path, ChannelOnly#{<<"title">> => <<"Different">>}, <<"different-body">>
    ),
    ?assertEqual(
        3,
        count(
            C,
            <<"SELECT count(*) AS count FROM enterprise_announcement_delivery WHERE system_id=$1">>,
            System
        )
    ),
    ?assertEqual(
        4,
        count(
            C,
            <<
                "SELECT count(*) AS count FROM enterprise_audit_event WHERE action='announcement.delivery.decided'"
                " AND actor_role='enterprise_integration_system' AND (detail->>'system_id')::bigint=$1"
            >>,
            System
        )
    ),
    assert_projected_once(State, Group, GroupId, Channel, ChannelId, Reader),
    assert_status(State, Credential, Path, MessageId),
    assert_concurrent_replay(State, Credential, Base#{<<"targets">> => [OrgTarget]}, System).

online_group_delivery(#{conn := C, port := Port} = State) ->
    Org = ?H:fixture(org_a, State),
    Group = ?H:fixture(grp_human, State),
    Reader = ?H:fixture(h_a1, State),
    ok = imboy_syn:init(),
    ok = ack_retry_cache:init_table(),
    ok = imboy_syn:join(Reader, <<"test">>, self(), <<"int66-online-fixture">>),
    try
        {System, {ExternalOrg, Secret} = Credential} = ?G:source(C, Org, <<"int66-online">>),
        Params = #{
            <<"title">> => <<"Live release notice">>,
            <<"body">> => <<"Read the rollout notice">>,
            <<"url">> => <<"https://oa.example.test/live">>,
            <<"targets">> => [target(<<"group">>, Group)]
        },
        [#{<<"state">> := <<"failed">>}] = send(
            State,
            Credential,
            <<"/api/internal/v1/announcements/int66-denied">>,
            Params,
            <<"denied">>
        ),
        assert_no_online_group_frame(),
        ok = enterprise_announcement_target_grant_repo:replace_tx(C, System, Org, [{group, Group}]),
        Path = <<"/api/internal/v1/announcements/int66-live">>,
        Key = <<"int66-live-first">>,
        Body = jsone:encode(Params),
        Headers = #{
            <<"content-type">> => <<"application/json">>,
            <<"x-imboy-organization">> => ExternalOrg,
            <<"idempotency-key">> => Key
        },
        Wire = ?H:signed_headers(Secret, <<"POST">>, Path, Body, Headers, sha256),
        #{status := 200, body := Result} = ?H:http(Port, <<"POST">>, Path, Body, Wire),
        #{<<"targets">> := [#{<<"state">> := <<"succeeded">>, <<"message_id">> := RowId}]} =
            jsone:decode(Result),
        assert_online_group_frame(C, RowId, Group),
        #{status := ReusedNonceStatus} = ?H:http(Port, <<"POST">>, Path, Body, Wire),
        ?assert(ReusedNonceStatus >= 400 andalso ReusedNonceStatus < 500),
        assert_no_online_group_frame(),
        [#{<<"message_id">> := RowId}] = send(State, Credential, Path, Params, Key),
        assert_no_online_group_frame()
    after
        ok = imboy_syn:leave(Reader, self())
    end.

sealed_policy_rejection(#{conn := C} = State) ->
    Org = ?H:fixture(org_a, State),
    Group = ?H:fixture(grp_human, State),
    Channel = ?H:fixture(chn_a1, State),
    {System, Credential} = ?G:source(C, Org, <<"int66-sealed-rejection">>),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, System, Org, [{group, Group}, {channel, Channel}]
    ),
    ok = meck:new(enterprise_internal_signature_repo, [passthrough, no_link]),
    try
        ok = meck:expect(enterprise_internal_signature_repo, authority_for_revocation_tx, fun(_) ->
            {ok, {ra, 7}}
        end),
        Path = <<"/api/internal/v1/announcements/int66-sealed-policy">>,
        Params = #{
            <<"title">> => <<"Sealed notice">>,
            <<"body">> => <<"Sealed authority rejects link_card delivery">>,
            <<"url">> => <<"https://oa.example.test/sealed">>,
            <<"targets">> => [target(<<"group">>, Group), target(<<"channel">>, Channel)]
        },
        First = send(State, Credential, Path, Params, <<"sealed-first">>),
        assert_sealed_rejections(First),
        Replay = send(State, Credential, Path, Params, <<"sealed-replay">>),
        assert_sealed_rejections(Replay),
        ?assertEqual(
            2,
            count(
                C,
                <<
                    "SELECT count(*) AS count FROM enterprise_announcement_delivery"
                    " WHERE system_id=$1 AND announcement_id='int66-sealed-policy'"
                >>,
                System
            )
        ),
        ?assertEqual(
            2,
            count(
                C,
                <<
                    "SELECT count(*) AS count FROM enterprise_audit_event"
                    " WHERE action='announcement.delivery.decided' AND (detail->>'system_id')::bigint=$1"
                    " AND detail->>'announcement_id'='int66-sealed-policy'"
                >>,
                System
            )
        )
    after
        meck:unload(enterprise_internal_signature_repo)
    end.

assert_sealed_rejections(Targets) ->
    Sorted = lists:sort(
        fun(A, B) -> maps:get(<<"target_id">>, A) =< maps:get(<<"target_id">>, B) end, Targets
    ),
    [
        #{
            <<"state">> := <<"failed">>,
            <<"failure_code">> := <<"security_gate_closed">>,
            <<"retryable">> := false
        },
        #{
            <<"state">> := <<"failed">>,
            <<"failure_code">> := <<"security_gate_closed">>,
            <<"retryable">> := false
        }
    ] = Sorted.

assert_online_group_frame(C, RowId, Group) ->
    #{<<"msg_id">> := WireId} = ?H:one(C, <<"SELECT msg_id FROM msg_c2g WHERE id=$1">>, [RowId]),
    GroupBin = integer_to_binary(Group),
    receive
        {timeout, _, Frame} when is_binary(Frame) ->
            ?assertMatch(
                #{
                    <<"id">> := WireId,
                    <<"type">> := <<"C2G">>,
                    <<"msg_type">> := <<"link_card">>,
                    <<"to">> := GroupBin,
                    <<"payload">> := #{
                        <<"link_card">> := #{<<"title">> := <<"Live release notice">>}
                    }
                },
                jsone:decode(Frame)
            )
    after 2000 ->
        error(first_online_group_frame_missing)
    end.

assert_no_online_group_frame() ->
    receive
        {timeout, _, Frame} when is_binary(Frame) -> error(unexpected_online_group_frame)
    after 150 ->
        ok
    end.

assert_projected_once(#{conn := C, port := Port}, Group, GroupId, Channel, ChannelId, Reader) ->
    Auth = ?G:session(Reader),
    GroupPath =
        <<"/api/v1/msg/history?chat_type=c2g&after_seq=0&peer_id=",
            (integer_to_binary(Group))/binary>>,
    #{status := 200, body := History} = ?H:http(Port, <<"GET">>, GroupPath, <<>>, Auth),
    ?assertMatch(
        #{<<"code">> := 0, <<"payload">> := #{<<"messages">> := [_]}}, jsone:decode(History)
    ),
    #{<<"msg_id">> := GroupWireId} = ?H:one(C, <<"SELECT msg_id FROM msg_c2g WHERE id=$1">>, [
        GroupId
    ]),
    ?assertMatch({_, _}, binary:match(History, GroupWireId)),
    ChannelPath = <<"/api/v1/channel/", (integer_to_binary(Channel))/binary, "/messages">>,
    #{status := 200, body := Feed} = ?H:http(Port, <<"GET">>, ChannelPath, <<>>, Auth),
    ?assertMatch(
        #{<<"code">> := 0, <<"payload">> := #{<<"list">> := [#{<<"id">> := ChannelId}]}},
        jsone:decode(Feed)
    ).

target(Type, Id) ->
    #{<<"type">> => Type, <<"id">> => Id}.

send(State, Credential, Path, Params, Key) ->
    #{status := 200, body := Body} = ?G:signed(State, Credential, Path, Params, Key),
    #{<<"targets">> := Targets} = jsone:decode(Body),
    Targets.

count(C, Sql, System) ->
    #{<<"count">> := Count} = ?H:one(C, Sql, [System]),
    Count.

assert_status(#{port := Port}, {ExternalOrg, Credential}, Path, MessageId) ->
    Headers = #{
        <<"x-imboy-organization">> => ExternalOrg,
        <<"content-type">> => <<"application/json">>
    },
    Wire = ?H:signed_headers(Credential, <<"GET">>, Path, <<>>, Headers, sha256),
    #{status := 200, body := Response} = ?H:http(Port, <<"GET">>, Path, <<>>, Wire),
    #{<<"targets">> := Results} = jsone:decode(Response),
    ?assertEqual(3, length(Results)),
    ?assert(
        lists:any(
            fun
                (#{<<"target_type">> := <<"organization">>, <<"message_id">> := Id}) ->
                    Id =:= MessageId;
                (_) ->
                    false
            end,
            Results
        )
    ).

assert_concurrent_replay(#{conn := C} = State, Credential, Params, System) ->
    Parent = self(),
    Ref = make_ref(),
    Path = <<"/api/internal/v1/announcements/t19-concurrent">>,
    [
        spawn(fun() ->
            Result =
                try
                    send(State, Credential, Path, Params, Key)
                catch
                    Class:Reason -> {Class, Reason}
                end,
            Parent ! {Ref, Result}
        end)
     || Key <- [<<"left">>, <<"right">>]
    ],
    Await = fun() ->
        receive
            {Ref, Result} -> Result
        after 15000 -> error(concurrent_request_timeout)
        end
    end,
    [#{<<"state">> := <<"succeeded">>, <<"message_id">> := MessageId}] = Await(),
    [#{<<"state">> := <<"succeeded">>, <<"message_id">> := MessageId}] = Await(),
    ?assertEqual(
        1,
        count(
            C,
            <<
                "SELECT count(*) AS count FROM enterprise_organization_announcement"
                " WHERE system_id=$1 AND announcement_id='t19-concurrent'"
            >>,
            System
        )
    ).
