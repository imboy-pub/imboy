-module(eb_pg_delivery_ack_fence_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

delivery_ack_fence_pg_test_() ->
    {setup, fun setup/0, fun eunit_runner:eunit_cleanup_db/1, fun(_Conn) ->
        {timeout, 60, fun check_fence/0}
    end}.

setup() ->
    case eunit_runner:eunit_setup_with_db() of
        {ok, Conn} ->
            ok = eb_pg_test_fixture:ensure_purge_role(),
            Conn;
        {error, Reason} ->
            error({scratch_pg_required, Reason})
    end.

check_fence() ->
    Scope = eb_pg_test_fixture:new_scope(),
    try
        verify_fence(Scope)
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

verify_fence(
    #{
        org_id := Org,
        workspace_id := Workspace,
        conversation_id := Conversation,
        contact_id := Contact
    } = Scope
) ->
    {ok, #{message := #{id := Message}}} = eb_pg_canonical_tx:accept_message(
        Org,
        Workspace,
        #{
            conversation_id => Conversation,
            message_id => eb_pg_test_fixture:id(),
            client_msg_id => <<"ack-fence-message">>,
            sender_type => contact,
            contact_id => Contact,
            body => <<"synthetic message">>,
            key_ref => eb_pg_test_fixture:key_ref(1)
        }
    ),
    Identity = maps:get(sales_identity_id, Scope),
    Ref = <<"identity:", (integer_to_binary(Identity))/binary>>,
    At = 1_767_225_600_123,
    Fact = #{
        id => eb_pg_test_fixture:id(),
        message_id => Message,
        conversation_id => Conversation,
        recipient => {identity, Identity},
        device_id => <<"qa-device">>,
        accepted_at_ms => At
    },
    {ok, #{acked_at := _}} = eb_pg_store:ack_delivery(
        Org,
        Workspace,
        #{
            id => eb_pg_test_fixture:id(),
            message_id => Message,
            recipient_ref => Ref,
            device_id => <<"qa-unowned">>,
            acked_at => At div 1000
        }
    ),
    {rollback, ack_fence_fixture_done} = elib_pg:with_tx(fun(Conn) ->
        verify_owned(Conn, Org, Workspace, Conversation, Message, Ref, Fact),
        elib_pg:abort({rollback, ack_fence_fixture_done})
    end).

verify_owned(Conn, Org, Workspace, Conversation, Message, Ref, Fact) ->
    {ok, 1} = elib_pg:execute(
        Conn,
        <<
            "UPDATE enterprise_conversation SET journal_cs_owned=true"
            " WHERE (organization_id,workspace_id,id) = ($1,$2,$3)"
        >>,
        [Org, Workspace, Conversation]
    ),
    Legacy = [
        Org,
        Workspace,
        eb_pg_test_fixture:id(),
        Message,
        Ref,
        <<"qa-device">>,
        maps:get(accepted_at_ms, Fact)
    ],
    OldWrite = fun() -> elib_pg:execute(Conn, eb_pg_store_sql:sql(ack_delivery), Legacy) end,
    assert_fenced(Conn, OldWrite),
    ok = eb_pg_store:project_delivery_ack_in(Conn, Org, Workspace, Fact),
    ok = eb_pg_store:project_delivery_ack_in(Conn, Org, Workspace, Fact),
    At = maps:get(accepted_at_ms, Fact),
    {ok, [#{<<"ack_ms">> := At, <<"version">> := 1}]} = elib_pg:query(
        Conn,
        <<
            "SELECT round(extract(epoch FROM acked_at)*1000)::bigint AS ack_ms,version"
            " FROM enterprise_message_delivery WHERE organization_id=$1 AND workspace_id=$2"
            " AND message_id=$3 AND recipient_ref=$4 AND device_id='qa-device'"
        >>,
        [Org, Workspace, Message, Ref]
    ),
    assert_fenced(Conn, OldWrite),
    assert_fenced(Conn, fun() ->
        elib_pg:execute(
            Conn,
            <<
                "UPDATE enterprise_message_delivery SET device_id='qa-moved'"
                " WHERE organization_id=$1 AND workspace_id=$2 AND message_id=$3 AND device_id='qa-device'"
            >>,
            [Org, Workspace, Message]
        )
    end).

assert_fenced(Conn, Write) ->
    {ok, [], []} = epgsql:squery(Conn, "SAVEPOINT delivery_ack_negative"),
    ?assertMatch({error, #error{code = <<"55000">>}}, Write()),
    {ok, [], []} = epgsql:squery(Conn, "ROLLBACK TO SAVEPOINT delivery_ack_negative"),
    {ok, [], []} = epgsql:squery(Conn, "RELEASE SAVEPOINT delivery_ack_negative").
