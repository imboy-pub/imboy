-module(group_member_eligibility_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(PATH, <<"/api/v1/group_member/eligibility">>).

eligibility_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun teardown/1, fun(State) ->
            [
                {"JWT eligibility is organization-scoped and read-only", fun() -> check(State) end},
                {"JWT workspace invitation rolls back a mixed batch, then accepts a valid batch",
                    fun() ->
                        check_invitation(State)
                    end}
            ]
        end}}.

teardown(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

check(#{conn := C, port := Port} = State) ->
    Group = ?H:fixture(grp_human, State),
    Workspace = ?H:fixture(ws_a1, State),
    Actor = ?H:fixture(h_a1, State),
    Eligible = ?H:fixture(h_a2, State),
    External = ?H:fixture(fr_b, State),
    Body = #{
        <<"workspace_id">> => Workspace,
        <<"group_id">> => Group,
        <<"user_ids">> => [Actor, Eligible, External]
    },
    Before = snapshot(C, Group, Workspace),
    Headers = session(Actor),
    #{status := 200, body := Json} = ?H:http(Port, <<"POST">>, ?PATH, Body, Headers),
    #{<<"code">> := 0, <<"payload">> := #{<<"items">> := [Own, Candidate, Cross]}} = jsone:decode(
        Json
    ),
    ?assertMatch(
        #{<<"user_id">> := Actor, <<"already_group_member">> := true, <<"eligible">> := false}, Own
    ),
    ?assertMatch(#{<<"user_id">> := Eligible, <<"eligible">> := true}, Candidate),
    ?assertMatch(#{<<"user_id">> := External, <<"eligible">> := false}, Cross),
    ?assertEqual(Before, snapshot(C, Group, Workspace)),
    #{status := 403} = ?H:http(Port, <<"POST">>, ?PATH, Body, session(External)),
    ?assertEqual(Before, snapshot(C, Group, Workspace)).

check_invitation(State) ->
    Scope = {throttle, three_second_once},
    Existing = lists:keymember(Scope, 1, supervisor:which_children(throttle_sup)),
    ok = throttle:setup(three_second_once, 1, 3000),
    try
        check_invitation_with_scope(State)
    after
        case Existing of
            true ->
                ok;
            false ->
                ok = supervisor:terminate_child(throttle_sup, Scope),
                ok = supervisor:delete_child(throttle_sup, Scope)
        end
    end.

check_invitation_with_scope(#{conn := C, port := Port} = State) ->
    Group = ?H:fixture(grp_human, State),
    Workspace = ?H:fixture(ws_a1, State),
    Actor = ?H:fixture(h_a1, State),
    Valid = ?H:fixture(h_a2, State),
    External = ?H:fixture(fr_b, State),
    Path = <<"/api/v1/group_member/join">>,
    Headers = session(Actor),
    Before = snapshot(C, Group, Workspace),
    Mixed = #{<<"gid">> => Group, <<"member_uids">> => [Valid, External]},
    #{status := 409, body := Denied} = ?H:http(Port, <<"POST">>, Path, Mixed, Headers),
    ?assertMatch(
        #{<<"code">> := 409, <<"payload">> := #{<<"rejected">> := [#{<<"user_id">> := External}]}},
        jsone:decode(Denied)
    ),
    ?assertEqual(Before, snapshot(C, Group, Workspace)),
    %% The normal group invite route permits one write per actor every three seconds.
    timer:sleep(3100),
    #{status := 200, body := Accepted} = ?H:http(
        Port, <<"POST">>, Path, Mixed#{<<"member_uids">> := [Valid]}, Headers
    ),
    ?assertMatch(#{<<"code">> := 0}, jsone:decode(Accepted)),
    ?assertMatch(
        #{<<"status">> := 1},
        ?H:one(
            C,
            <<"SELECT status FROM group_member WHERE group_id=$1 AND user_id=$2">>,
            [Group, Valid]
        )
    ),
    ?assertEqual(
        maps:get(<<"workspace_members">>, Before),
        maps:get(<<"workspace_members">>, snapshot(C, Group, Workspace))
    ).

snapshot(C, Group, Workspace) ->
    ?H:one(
        C,
        <<
            "SELECT (SELECT count(*) FROM group_member WHERE group_id=$1) AS group_members,"
            "(SELECT count(*) FROM workspace_member WHERE workspace_id=$2) AS workspace_members"
        >>,
        [Group, Workspace]
    ).

session(Uid) ->
    Did = <<"eligibility-", (integer_to_binary(Uid))/binary>>,
    {ok, Epoch} = elib_pg:with_tx(fun(C) ->
        {ok, _} = enterprise_oa_login_repo:device_tx(C, Uid, Did, #{}),
        {ok, #{<<"epoch">> := E}} = enterprise_oa_login_repo:epoch_tx(C, Uid),
        {ok, E}
    end),
    #{<<"token">> := Token} = token_ds:issue_device_session(Uid, Did, Epoch),
    Key = <<"synthetic-t11-device-key">>,
    ok = app_version_ds:set_sign_key(<<"synthetic">>, <<"t11">>, <<"synthetic.t11">>, Key),
    Signed = #{
        <<"cos">> => <<"synthetic">>,
        <<"vsn">> => <<"t11">>,
        <<"pkg">> => <<"synthetic.t11">>,
        <<"did">> => Did,
        <<"method">> => <<"sha256">>,
        <<"sign">> => elib_hasher:hmac_sha256(<<Did/binary, "|t11|synthetic|synthetic.t11">>, Key)
    },
    maps:merge(Signed, ?H:auth(Token)).
