-module(enterprise_announcement_delivery_repo_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(SYSTEM, 986712).
-define(ORG, 986701).
-define(OWNER, 986703).
-define(READER, 986704).

delivery_pg_test_() ->
    case os:getenv("T19_INTTEST_PG_USER") of
        false ->
            [];
        _ ->
            {timeout, 900,
                {setup, fun setup/0, fun inttest_marker_db:release/1, fun(#{conn := Conn} = State) ->
                    [
                        {"successful targets replay and only retryable failures reopen", fun() ->
                            delivery(Conn)
                        end},
                        {"an aborted delivery leaves no pending claim", fun() ->
                            aborted_claim(Conn)
                        end},
                        {"organization readers need current organization membership", fun() ->
                            readership(Conn)
                        end},
                        {"a competing claim replays the committed message", fun() ->
                            competing_claim(State)
                        end}
                    ]
                end}}
    end.

setup() ->
    State = inttest_marker_db:provision(#{
        env_prefix => <<"T19_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    Conn = maps:get(conn, State),
    try
        seed(Conn),
        State
    catch
        Class:Reason:Stack ->
            inttest_marker_db:release(State),
            erlang:raise(Class, Reason, Stack)
    end.

seed(Conn) ->
    exec(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'fixture','t19_delivery_owner','127.0.0.1','fixture')"
        >>,
        [?OWNER]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'fixture','t18_reader','127.0.0.1','fixture')"
        >>,
        [?READER]
    ),
    exec(
        Conn,
        <<"INSERT INTO organization(id,name,owner_id,status) VALUES ($1,'T19',$2,'active')">>,
        [?ORG, ?OWNER]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_system(id,name,display_name,status)"
            " VALUES ($1,'t19_fixture','T19 system','active')"
        >>,
        [?SYSTEM]
    ),
    exec(
        Conn,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled) VALUES ($1,'t19-org',$2,true)"
        >>,
        [?SYSTEM, ?ORG]
    ).

delivery(Conn) ->
    Org = {?SYSTEM, ?ORG, <<"notice-1">>, organization, ?ORG},
    Group = {?SYSTEM, ?ORG, <<"notice-1">>, group, 986707},
    Channel = {?SYSTEM, ?ORG, <<"notice-1">>, channel, 986708},
    Digest = crypto:hash(sha256, <<"original">>),
    Altered = crypto:hash(sha256, <<"changed">>),
    transaction(Conn, fun() ->
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Org, Digest),
        ?assertMatch(
            {ok, #{<<"state">> := <<"succeeded">>}},
            enterprise_announcement_delivery_repo:succeed_tx(Conn, Org, 10)
        ),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Group, Digest),
        ?assertMatch(
            {ok, #{<<"retryable">> := true}},
            enterprise_announcement_delivery_repo:fail_tx(
                Conn, Group, <<"temporarily_unavailable">>, true
            )
        ),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Channel, Digest),
        {ok, _} = enterprise_announcement_delivery_repo:fail_tx(
            Conn, Channel, <<"target_denied">>, false
        )
    end),
    transaction(Conn, fun() ->
        ?assertMatch(
            {ok, {replay, #{<<"message_id">> := 10}}},
            enterprise_announcement_delivery_repo:claim_tx(Conn, Org, Digest)
        ),
        ?assertEqual(
            {error, idempotency_conflict},
            enterprise_announcement_delivery_repo:claim_tx(Conn, Group, Altered)
        ),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Group, Digest),
        ?assertMatch(
            {ok, #{<<"state">> := <<"succeeded">>, <<"message_id">> := 11}},
            enterprise_announcement_delivery_repo:succeed_tx(Conn, Group, 11)
        ),
        ?assertMatch(
            {ok, {replay, #{<<"failure_code">> := <<"target_denied">>}}},
            enterprise_announcement_delivery_repo:claim_tx(Conn, Channel, Digest)
        )
    end).

aborted_claim(Conn) ->
    Key = {?SYSTEM, ?ORG, <<"notice-aborted">>, organization, ?ORG},
    Digest = crypto:hash(sha256, <<"aborted payload">>),
    ?assertError(
        injected_failure,
        transaction(Conn, fun() ->
            {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Key, Digest),
            error(injected_failure)
        end)
    ),
    transaction(Conn, fun() ->
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Key, Digest),
        {ok, _} = enterprise_announcement_delivery_repo:succeed_tx(Conn, Key, 20)
    end),
    transaction(Conn, fun() ->
        ?assertMatch(
            {ok, {replay, #{<<"message_id">> := 20}}},
            enterprise_announcement_delivery_repo:claim_tx(Conn, Key, Digest)
        )
    end).

readership(Conn) ->
    Access = fun() ->
        enterprise_organization_announcement_access:authorize_tx(Conn, ?ORG, ?READER)
    end,
    Find = fun(MessageId) ->
        enterprise_organization_announcement_access:find_message_tx(Conn, ?ORG, ?READER, MessageId)
    end,
    Page = fun(Limit, Cursor) ->
        enterprise_organization_announcement_access:page_messages_tx(
            Conn, ?ORG, ?READER, Limit, Cursor
        )
    end,
    transaction(Conn, fun() ->
        OrgKey = {?SYSTEM, ?ORG, <<"t18-org">>, organization, ?ORG},
        ChannelKey = {?SYSTEM, ?ORG, <<"t18-channel">>, channel, 986708},
        Digest = crypto:hash(sha256, <<"t18 payload">>),
        OldKey = setelement(3, OrgKey, <<"t18-org-older">>),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, OldKey, Digest),
        {ok, _} = enterprise_announcement_delivery_repo:succeed_tx(Conn, OldKey, 29),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, OrgKey, Digest),
        {ok, _} = enterprise_announcement_delivery_repo:succeed_tx(Conn, OrgKey, 30),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, ChannelKey, Digest),
        {ok, _} = enterprise_announcement_delivery_repo:succeed_tx(Conn, ChannelKey, 31),
        ?assertEqual({error, not_found}, Access()),
        ?assertEqual({error, not_found}, Find(30)),
        exec(
            Conn,
            <<
                "INSERT INTO organization_member(organization_id,user_id,role,status)"
                " VALUES ($1,$2,'member','active')"
            >>,
            [?ORG, ?READER]
        ),
        ?assertEqual(ok, Access()),
        ?assertMatch({ok, #{<<"message_id">> := 30}}, Find(30)),
        ?assertEqual({error, not_found}, Find(31)),
        {ok, [#{<<"message_id">> := 30, <<"finished_at">> := FinishedAt}]} = Page(1, first),
        {ok, Older} = Page(100, {FinishedAt, 30}),
        OlderIds = [Id || #{<<"message_id">> := Id} <- Older],
        ?assert(lists:member(29, OlderIds)),
        ?assertNot(lists:member(30, OlderIds) orelse lists:member(31, OlderIds)),
        exec(
            Conn,
            <<
                "UPDATE organization_member SET status='suspended'"
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [?ORG, ?READER]
        ),
        ?assertEqual({error, not_found}, Access()),
        ?assertEqual({error, not_found}, Find(30)),
        ?assertEqual({error, not_found}, Page(1, first)),
        exec(
            Conn,
            <<
                "UPDATE organization_member SET status='active'"
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [?ORG, ?READER]
        ),
        exec(Conn, <<"UPDATE organization SET status='archived' WHERE id=$1">>, [?ORG]),
        ?assertEqual({error, not_found}, Access())
    end).

competing_claim(#{conn := Conn, server := Server, db := Db}) ->
    Opts = maps:merge(
        maps:without([maint_db, connect_extra], Server),
        (maps:get(connect_extra, Server, #{}))#{database => Db, timeout => 10000}
    ),
    {ok, Other} = inttest_marker_db:safe_connect(Opts),
    Key = {?SYSTEM, ?ORG, <<"notice-competing">>, organization, ?ORG},
    Digest = crypto:hash(sha256, <<"concurrent good payload">>),
    try
        exec(Conn, <<"BEGIN">>, []),
        {ok, claimed} = enterprise_announcement_delivery_repo:claim_tx(Conn, Key, Digest),
        exec(Other, <<"BEGIN">>, []),
        exec(Other, <<"SET LOCAL lock_timeout='300ms'">>, []),
        ?assertMatch(
            {error, #error{code = <<"55P03">>}},
            enterprise_announcement_delivery_repo:claim_tx(Other, Key, Digest)
        ),
        exec(Other, <<"ROLLBACK">>, []),
        {ok, _} = enterprise_announcement_delivery_repo:succeed_tx(Conn, Key, 40),
        exec(Conn, <<"COMMIT">>, []),
        transaction(Other, fun() ->
            ?assertMatch(
                {ok, {replay, #{<<"message_id">> := 40}}},
                enterprise_announcement_delivery_repo:claim_tx(Other, Key, Digest)
            )
        end)
    after
        exec(Conn, <<"ROLLBACK">>, []),
        epgsql:close(Other)
    end.

transaction(Conn, Fun) ->
    exec(Conn, <<"BEGIN">>, []),
    try
        Fun(),
        exec(Conn, <<"COMMIT">>, [])
    catch
        Class:Reason:Stack ->
            exec(Conn, <<"ROLLBACK">>, []),
            erlang:raise(Class, Reason, Stack)
    end.

exec(Conn, Sql, Params) ->
    ?assertMatch({ok, _}, elib_pg:query(Conn, Sql, Params)).
