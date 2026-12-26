-module(enterprise_announcement_offline_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(G, enterprise_announcement_group_http_pg_tests).

offline_announcement_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun cleanup/1, fun(State) ->
            {"important announcement is durable, rechecks revocation/reads and stores provider acceptance",
                fun() -> offline(State) end}
        end}}.

cleanup(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

offline(#{conn := Conn, port := Port} = State) ->
    Worker = whereis(enterprise_announcement_push_worker),
    ok = suspend_worker(Worker),
    try
        Org = ?H:fixture(org_a, State),
        Owner = ?H:fixture(h_a1, State),
        Withdrawn = ?H:fixture(h_a2, State),
        Read = ?H:fixture(h_a3, State),
        {System, Credential} = ?G:source(Conn, Org, <<"t20-announcement-system">>),
        ok = enterprise_announcement_target_grant_repo:replace_tx(
            Conn, System, Org, [{organization, Org}]
        ),
        Path = <<"/api/internal/v1/announcements/t20-offline">>,
        Body = #{
            <<"title">> => <<"Isolated title">>,
            <<"body">> => <<"Never send to provider">>,
            <<"url">> => <<"https://oa.example.test/offline">>,
            <<"important">> => true,
            <<"targets">> => [#{<<"type">> => <<"organization">>, <<"id">> => Org}]
        },
        MessageId = publish(State, Credential, Path, Body),
        MessageId = publish(State, Credential, Path, Body),
        #{<<"n">> := Total} = ?H:one(
            Conn,
            <<
                "SELECT count(*) AS n FROM enterprise_organization_announcement_push WHERE message_id=$1"
            >>,
            [MessageId]
        ),
        ?assert(Total >= 3),
        check_read(Port, Org, Read, MessageId),
        ok = ?H:sql_exec(
            Conn,
            <<
                "UPDATE organization_member SET status='removed' WHERE organization_id=$1 AND user_id=$2"
            >>,
            [Org, Withdrawn]
        ),
        deliver_with_provider_probe(Conn, Org, MessageId, Owner, Read, Withdrawn),
        Denied = <<(detail_path(Org, MessageId))/binary, "/read">>,
        WithdrawnAuth = session(Withdrawn),
        #{status := 404} = ?H:http(Port, <<"POST">>, Denied, <<>>, WithdrawnAuth),
        ok
    after
        ok = resume_worker(Worker)
    end.

suspend_worker(undefined) -> ok;
suspend_worker(Worker) -> sys:suspend(Worker).

resume_worker(undefined) -> ok;
resume_worker(Worker) -> sys:resume(Worker).

publish(State, Credential, Path, Body) ->
    #{status := 200, body := Response} =
        ?G:signed(State, Credential, Path, Body, <<"t20-offline">>),
    #{<<"targets">> := [#{<<"state">> := <<"succeeded">>, <<"message_id">> := MessageId}]} =
        jsone:decode(Response),
    MessageId.

check_read(Port, Org, User, MessageId) ->
    Auth = session(User),
    Path = detail_path(Org, MessageId),
    ?assertMatch(#{<<"payload">> := #{<<"read">> := false}}, get(Port, Path, Auth)),
    ReadPath = <<Path/binary, "/read">>,
    lists:foreach(
        fun(_) ->
            #{status := 200, body := Body} = ?H:http(Port, <<"POST">>, ReadPath, <<>>, Auth),
            ?assertMatch(#{<<"payload">> := #{<<"read">> := true}}, jsone:decode(Body))
        end,
        [1, 2]
    ),
    ?assertMatch(#{<<"payload">> := #{<<"read">> := true}}, get(Port, Path, Auth)).

get(Port, Path, Auth) ->
    #{status := 200, body := Body} = ?H:http(Port, <<"GET">>, Path, <<>>, Auth),
    jsone:decode(Body).

deliver_with_provider_probe(Conn, Org, Id, Owner, Read, Withdrawn) ->
    Parent = self(),
    ok = meck:new(push_notification_logic, [passthrough, no_link]),
    try
        ok = meck:expect(
            push_notification_logic,
            notify_organization_announcement,
            fun(Uid, Organization, Message, Guard) ->
                case Guard() of
                    true ->
                        Parent ! {accepted, Uid, Organization, Message},
                        provider_accepted;
                    false ->
                        skipped
                end
            end
        ),
        ok = enterprise_announcement_push_worker:run_once(),
        ok = enterprise_announcement_push_worker:run_once(),
        Accepted = [User || {accepted, User, O, M} <- process_info_messages(), O =:= Org, M =:= Id],
        ?assertEqual([Owner], lists:filter(fun(User) -> User =:= Owner end, Accepted)),
        ?assertNot(lists:member(Read, Accepted)),
        ?assertNot(lists:member(Withdrawn, Accepted)),
        ?assertEqual(<<"provider_accepted">>, push_state(Conn, Id, Owner)),
        ?assertEqual(<<"skipped">>, push_state(Conn, Id, Read)),
        ?assertEqual(<<"skipped">>, push_state(Conn, Id, Withdrawn))
    after
        meck:unload(push_notification_logic)
    end.

process_info_messages() ->
    receive
        {accepted, _, _, _} = Message -> [Message | process_info_messages()]
    after 0 ->
        []
    end.

push_state(Conn, Id, Uid) ->
    #{<<"state">> := State} = ?H:one(
        Conn,
        <<
            "SELECT state FROM enterprise_organization_announcement_push WHERE message_id=$1 AND user_id=$2"
        >>,
        [Id, Uid]
    ),
    State.

detail_path(Org, Id) ->
    <<"/api/v1/organizations/", (integer_to_binary(Org))/binary, "/announcements/",
        (integer_to_binary(Id))/binary>>.

session(Uid) ->
    Did = <<"t20-test-", (integer_to_binary(Uid))/binary>>,
    {ok, Epoch} = elib_pg:with_tx(fun(C) ->
        {ok, _} = enterprise_oa_login_repo:device_tx(C, Uid, Did, #{}),
        {ok, #{<<"epoch">> := E}} = enterprise_oa_login_repo:epoch_tx(C, Uid),
        {ok, E}
    end),
    #{<<"token">> := Token} = token_ds:issue_device_session(Uid, Did, Epoch),
    Key = <<"synthetic-t20-device-key">>,
    ok = app_version_ds:set_sign_key(<<"synthetic">>, <<"t20">>, <<"synthetic.t20">>, Key),
    Signed = #{
        <<"cos">> => <<"synthetic">>,
        <<"vsn">> => <<"t20">>,
        <<"pkg">> => <<"synthetic.t20">>,
        <<"did">> => Did,
        <<"method">> => <<"sha256">>,
        <<"sign">> => elib_hasher:hmac_sha256(<<Did/binary, "|t20|synthetic|synthetic.t20">>, Key)
    },
    maps:merge(Signed, ?H:auth(Token)).
