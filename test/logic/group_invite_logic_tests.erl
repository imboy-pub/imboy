-module(group_invite_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(KEY, <<"synthetic-server-key-32-bytes-long-only-tests">>).

mocks() ->
    [
        {config_ds, [{env, 2, fun(jwt_key, <<>>) -> ?KEY end}]},
        {group_member_ds, [
            {is_member, 2, fun
                (101, 7) -> true;
                (_, _) -> false
            end}
        ]},
        {group_member_logic, [
            {get_group_capacity, 1, fun(101) ->
                #{<<"member_max">> => 100, <<"member_count">> => 100}
            end},
            %% A full group must not be rejected by cached hints: the DS rechecks
            %% active rows under the group lock. The QR path also carries the WAL
            %% rejoin request id.
            {join_group, 4, fun(<<"scan_qr_code">>, 8, 101, Options) ->
                ?assertEqual(7, maps:get(invite_issuer, Options)),
                ?assertEqual(32, byte_size(maps:get(journal_request_id, Options))),
                ?assertNot(maps:is_key(max_members, Options)),
                ?assertNot(maps:is_key(current_count, Options)),
                ok
            end}
        ]}
    ].

invite_key() -> crypto:mac(hmac, sha256, ?KEY, <<"imboy/group-invite/v1">>).
claims() ->
    Now = erlang:system_time(second),
    #{
        <<"aud">> => <<"group_invite_v1">>,
        <<"sub">> => <<"group_invite_v1">>,
        <<"gid">> => <<"101">>,
        <<"inviter_uid">> => <<"7">>,
        <<"iat">> => Now,
        <<"exp">> => Now + 3600
    }.

authorized_issue_and_redeem_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        {ok, #{<<"token">> := Token, <<"gid">> := <<"101">>, <<"exp">> := Exp}} =
            group_invite_logic:issue(7, 101),
        {ok, Claims} = imboy_jwt:verify(Token, invite_key()),
        ?assertEqual(<<"101">>, maps:get(<<"gid">>, Claims)),
        ?assertEqual(<<"7">>, maps:get(<<"inviter_uid">>, Claims)),
        ?assertEqual(Exp, maps:get(<<"exp">>, Claims) * 1000),
        ?assertMatch({error, _}, imboy_jwt:verify(Token, ?KEY)),
        ?assertEqual(ok, group_invite_logic:redeem(8, 101, Token))
    end).

outsider_cannot_mint_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        ?assertMatch({error, {403, _}}, group_invite_logic:issue(8, 101))
    end).

other_group_and_legacy_checksum_rejected_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        {ok, #{<<"token">> := Token}} = group_invite_logic:issue(7, 101),
        ?assertMatch({error, {403, _}}, group_invite_logic:redeem(8, 102, Token)),
        ?assertMatch(
            {error, {403, _}},
            group_invite_logic:redeem(8, 101, <<"0123456789abcdef0123456789abcdef">>)
        ),
        ?assertNot(meck:called(group_member_logic, join_group, ['_', '_', '_', '_']))
    end).

invalid_claims_and_signatures_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        Claims = claims(),
        Now = erlang:system_time(second),
        Invalid = [
            imboy_jwt:sign(Claims#{<<"exp">> => Now - 1}, invite_key()),
            imboy_jwt:sign(Claims#{<<"aud">> => <<"tk">>}, invite_key()),
            imboy_jwt:sign(Claims#{<<"inviter_uid">> => <<"0">>}, invite_key()),
            imboy_jwt:sign(Claims#{<<"inviter_uid">> => <<"not-an-integer">>}, invite_key()),
            imboy_jwt:sign(Claims#{<<"exp">> => Now + 604801}, invite_key()),
            imboy_jwt:sign(Claims, ?KEY),
            imboy_jwt:sign(Claims, <<"synthetic-app-shipped-key-is-not-server-key">>)
        ],
        lists:foreach(
            fun(Token) ->
                ?assertMatch({error, {403, _}}, group_invite_logic:redeem(8, 101, Token))
            end,
            Invalid
        ),
        ?assertNot(meck:called(group_member_logic, join_group, ['_', '_', '_', '_']))
    end).

revoked_inviter_rejected_at_transaction_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        {ok, #{<<"token">> := Token}} = group_invite_logic:issue(7, 101),
        meck:expect(group_member_logic, join_group, fun(_, _, _, Options) ->
            ?assertEqual(7, maps:get(invite_issuer, Options)),
            {error, invalid_group_invitation}
        end),
        ?assertMatch({error, {403, _}}, group_invite_logic:redeem(8, 101, Token))
    end).

missing_server_key_fails_closed_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        meck:expect(config_ds, env, fun(jwt_key, <<>>) -> <<>> end),
        ?assertMatch({error, {503, _}}, group_invite_logic:issue(7, 101)),
        ?assertMatch({error, {503, _}}, group_invite_logic:redeem(8, 101, <<"token">>))
    end).

public_self_join_requires_explicit_server_policy_test_() ->
    ?WITH_MECKS(
        [
            {group_ds, [
                {find_by_id, 2, fun
                    (1, _) -> #{<<"status">> => 1, <<"type">> => 1, <<"join_limit">> => 1};
                    (2, _) -> #{<<"status">> => 1, <<"type">> => 2, <<"join_limit">> => 1};
                    (3, _) -> #{<<"status">> => 1, <<"type">> => 1, <<"join_limit">> => 2};
                    (4, _) -> #{<<"status">> => 0, <<"type">> => 1, <<"join_limit">> => 1};
                    (_, _) -> {error, unavailable}
                end}
            ]}
        ],
        fun() ->
            ?assert(group_invite_logic:allows_public_join(1)),
            lists:foreach(
                fun(Gid) ->
                    ?assertNot(group_invite_logic:allows_public_join(Gid))
                end,
                [2, 3, 4, 5]
            )
        end
    ).

verified_qr_rejoin_uses_only_wal_after_cutover_test() ->
    pure_mock_fixture:run(fun() ->
        Token = imboy_jwt:sign(claims(), invite_key()),
        Request = crypto:hash(sha256, Token),
        Key = {101, 3, 8, 2},
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{with_tx, 2, fun(F, _) -> F(tx) end}]},
                {group_member_ds, [
                    {authorize_journal_rejoin_tx, 4, fun(tx, 101, 8, 7) -> {ok, 3, 10} end}
                ]},
                {group_rejoin_intent_repo, [
                    {stage_tx, 4, fun(tx, K, {7, 1, R}, {10, 19}) when K =:= Key, R =:= Request ->
                        {ok, 19}
                    end},
                    {fetch, 2, fun(K, 7) when K =:= Key -> {ok, 10, 19, {inviter, 7, 1}} end}
                ]},
                {imboy_journal, [
                    {group_member_status, 5, fun(101, <<"tenant">>, 3, 7, _) ->
                        {ok, {ok, active, 1}, peer}
                    end},
                    {group_rejoin_context, 5, fun(<<"tenant">>, 101, 3, 8, _) ->
                        {ok, {ok, 2, 19}, peer}
                    end},
                    {rejoin_group, 9, fun(<<"tenant">>, 101, 3, 8, 2, 19, 10, {inviter, 7, 1}, _) ->
                        {ok, {ok, committed, <<"receipt">>, <<"c2gctl:101">>, 1}, peer}
                    end}
                ]}
            ],
            fun() ->
                Options = #{
                    invite_issuer => 7,
                    journal_request_id => Request,
                    max_members => 10,
                    current_count => 10
                },
                ?assertEqual(
                    {ok, journal_rejoined},
                    group_member_logic:join_group(<<"scan_qr_code">>, 8, 101, Options)
                ),
                ?assertEqual(0, meck:num_calls(group_member_ds, join_group, 5)),
                ?assertEqual(1, meck:num_calls(imboy_journal, rejoin_group, 9))
            end
        )
    end).

redeem_capacity_conflict_has_409_code_test_() ->
    ?WITH_MECKS(mocks(), fun() ->
        {ok, #{<<"token">> := Token}} = group_invite_logic:issue(7, 101),
        meck:expect(group_member_logic, join_group, fun(_, _, _, Options) ->
            ?assertEqual(7, maps:get(invite_issuer, Options)),
            ?assertEqual(32, byte_size(maps:get(journal_request_id, Options))),
            {error, group_capacity_reached}
        end),
        ?assertEqual(
            {error, {409, <<"群成员已满"/utf8>>}},
            group_invite_logic:redeem(8, 101, Token)
        )
    end).

verified_self_qr_is_read_only_test() ->
    check_self_qr({ok, {ok, active, 1}, peer}, ok).

revoked_self_qr_denied_test() ->
    check_self_qr({ok, {ok, revoked, 2}, peer}, {error, invalid_group_invitation}).

unavailable_self_qr_denied_test() ->
    check_self_qr({error, timeout}, {error, group_rejoin_unavailable}).

check_self_qr(Status, Expected) ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{with_tx, 2, fun(F, _) -> F(tx) end}]},
                {group_member_ds, [
                    {authorize_journal_rejoin_tx, 4, fun(tx, 101, 7, 7) -> {ok, 3, 10} end}
                ]},
                {imboy_journal, [
                    {group_member_status, 5, fun(101, <<"tenant">>, 3, 7, _) ->
                        Status
                    end},
                    {group_rejoin_context, 5, fun(_, _, _, _, _) ->
                        {ok, {error, group_member_version_mismatch}, peer}
                    end}
                ]}
            ],
            fun() ->
                Options = #{invite_issuer => 7, journal_request_id => crypto:hash(sha256, <<"qr">>)},
                ?assertEqual(
                    Expected, group_member_logic:join_group(<<"scan_qr_code">>, 7, 101, Options)
                ),
                ?assertEqual(1, meck:num_calls(group_member_ds, authorize_journal_rejoin_tx, 4)),
                ?assertEqual(1, meck:num_calls(imboy_journal, group_member_status, 5)),
                ?assertEqual(0, meck:num_calls(imboy_journal, group_rejoin_context, 5)),
                ?assertEqual(0, meck:num_calls(imboy_journal, rejoin_group, 9)),
                ?assertEqual(0, meck:num_calls(group_member_ds, join_group, 5))
            end
        )
    end).
