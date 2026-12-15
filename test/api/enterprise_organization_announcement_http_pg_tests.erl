-module(enterprise_organization_announcement_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(G, enterprise_announcement_group_http_pg_tests).

organization_read_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun cleanup/1, fun(State) ->
            {"active Humans read organization announcements without subscribing and a removed Human cannot",
                fun() -> readers(State) end}
        end}}.

cleanup(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

readers(#{conn := Conn} = State) ->
    Org = ?H:fixture(org_a, State),
    Channel = ?H:fixture(chn_a1, State),
    {System, Credential} = ?G:source(Conn, Org, <<"t19-announcement-system">>),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        Conn, System, Org, [{channel, Channel}, {organization, Org}]
    ),
    Path = <<"/api/internal/v1/announcements/t18-read">>,
    Params = #{
        <<"title">> => <<"Release notice">>,
        <<"body">> => <<"Review the announcement in OA">>,
        <<"url">> => <<"https://oa.example.test/release">>,
        <<"important">> => true,
        <<"targets">> => [
            #{<<"type">> => <<"organization">>, <<"id">> => Org},
            #{<<"type">> => <<"channel">>, <<"id">> => Channel}
        ]
    },
    #{status := 200, body := Response} = ?G:signed(
        State, Credential, Path, Params, <<"t18-reader">>
    ),
    #{
        <<"targets">> := [
            #{<<"state">> := <<"succeeded">>, <<"message_id">> := MessageId},
            #{<<"state">> := <<"succeeded">>, <<"message_id">> := ChannelId}
        ]
    } = jsone:decode(Response),
    assert_readers(State, Org, MessageId, ChannelId).

assert_readers(#{conn := C, port := Port} = State, Org, MessageId, ChannelId) ->
    Owner = ?H:fixture(h_a1, State),
    Employee = ?H:fixture(h_a2, State),
    Channel = ?H:fixture(chn_a1, State),
    ok = ?H:sql_exec(
        C, <<"DELETE FROM channel_subscription WHERE channel_id=$1 AND user_id=$2">>, [
            Channel, Employee
        ]
    ),
    OwnerAuth = session(Owner),
    EmpAuth = session(Employee),
    Id = integer_to_binary(MessageId),
    List = <<"/api/v1/organizations/", (integer_to_binary(Org))/binary, "/announcements">>,
    Path = <<List/binary, "/", Id/binary>>,
    lists:foreach(
        fun(Headers) ->
            #{status := 200, body := Body} = ?H:http(Port, <<"GET">>, Path, <<>>, Headers),
            ?assertMatch(
                #{
                    <<"payload">> := #{
                        <<"message_id">> := Id,
                        <<"title">> := <<"Release notice">>,
                        <<"sender_display_name">> := <<"t19-announcement-system">>,
                        <<"important">> := true
                    }
                },
                jsone:decode(Body)
            )
        end,
        [OwnerAuth, EmpAuth]
    ),
    #{status := 200, body := Page} = ?H:http(Port, <<"GET">>, List, <<>>, EmpAuth),
    ?assertMatch(
        #{
            <<"payload">> := #{
                <<"items">> := [#{<<"message_id">> := Id}], <<"next_cursor">> := null
            }
        },
        jsone:decode(Page)
    ),
    Other = <<List/binary, "/", (integer_to_binary(ChannelId))/binary>>,
    #{status := 404} = ?H:http(Port, <<"GET">>, Other, <<>>, EmpAuth),
    ok = ?H:sql_exec(
        C,
        <<"UPDATE organization_member SET status='removed' WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Employee]
    ),
    #{status := 404} = ?H:http(Port, <<"GET">>, Path, <<>>, EmpAuth),
    #{status := 404} = ?H:http(Port, <<"GET">>, List, <<>>, EmpAuth),
    ok.

session(Uid) ->
    Did = <<"t19-test-", (integer_to_binary(Uid))/binary>>,
    {ok, Epoch} = elib_pg:with_tx(fun(C) ->
        {ok, _} = enterprise_oa_login_repo:device_tx(C, Uid, Did, #{}),
        {ok, #{<<"epoch">> := E}} = enterprise_oa_login_repo:epoch_tx(C, Uid),
        {ok, E}
    end),
    #{<<"token">> := Token} = token_ds:issue_device_session(Uid, Did, Epoch),
    Key = <<"synthetic-t19-device-key">>,
    ok = app_version_ds:set_sign_key(<<"synthetic">>, <<"t19">>, <<"synthetic.t19">>, Key),
    Signed = #{
        <<"cos">> => <<"synthetic">>,
        <<"vsn">> => <<"t19">>,
        <<"pkg">> => <<"synthetic.t19">>,
        <<"did">> => Did,
        <<"method">> => <<"sha256">>,
        <<"sign">> => elib_hasher:hmac_sha256(<<Did/binary, "|t19|synthetic|synthetic.t19">>, Key)
    },
    maps:merge(Signed, ?H:auth(Token)).
