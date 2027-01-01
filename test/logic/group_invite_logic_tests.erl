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
                {elib_pg, [
                    {with_tx, 2, fun(F, _) -> F(tx) end},
                    %% This preexisting ordinary personal group keeps the
                    %% legacy WAL command; workspace staging is separate.
                    {query, 3, fun(tx, <<"SELECT scope FROM ",_/binary>>, [101]) ->
                        {ok, [#{<<"scope">> => <<"personal">>}]}
                    end}
                ]},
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

%% The first append committed in Ra but its PG projection is still at the
%% exact preceding revoked generation. Only the stored QR identity may
%% retrieve the existing typed receipt. No parent grant or intent write.
workspace_qr_replay_before_projection_test() ->
    pure_mock_fixture:run(fun() ->
        Token = imboy_jwt:sign(claims(), invite_key()),
        Request = crypto:hash(sha256, Token),
        Key = {101, 3, 8, 2},
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
        pure_mock_fixture:with_mocks([
            {elib_pg, [
                {with_tx, 2, fun(F, _) -> F(tx) end},
                {query, 3, fun
                    (tx, <<"SELECT scope FROM ",_/binary>>, [101]) ->
                        {ok, [#{<<"scope">> => <<"workspace">>}]};
                    (tx, <<"SELECT 1 AS eligible FROM ",_/binary>>=Sql, [101,3,8,2,7]) ->
                        %% Only the exact previous revoke, or new projected
                        %% generation, may satisfy this read-only query.
                        ?assertNotEqual(nomatch,binary:match(Sql,<<"=$4::bigint+1)">>)),
                        ?assertNotEqual(nomatch,binary:match(Sql,<<"OR (NOT public.fn_msg_journal_c2g_current_member">>)),
                        ?assertNotEqual(nomatch,binary:match(Sql,<<"max(rv.member_version)">>)),
                        ?assertNotEqual(nomatch,binary:match(Sql,<<"rv.user_id=$3)=$4)">>)),
                        {ok, [#{<<"eligible">> => 1}]}
                end}
            ]},
            {group_member_ds, [
                {authorize_journal_rejoin_tx, 4, fun(tx,101,8,7) -> {ok,3,10} end}
            ]},
            {group_rejoin_intent_repo, [
                {matches_request_tx, 4, fun(tx,K,7,R) ->
                    case K =:= Key andalso R =:= Request of
                        true -> ok;
                        false -> {error,group_rejoin_intent_conflict}
                    end
                end},
                {stage_tx, 4, fun(_,_,_,_) -> error(unexpected_new_intent) end},
                {fetch, 2, fun(K,7) when K=:=Key -> {ok,10,19,{inviter,7,1}} end}
            ]},
            {group_parent_authority_intent_repo, [
                {reserve_tx,5,fun(_,_,_,_,_) -> error(unexpected_parent_grant) end},
                {stage_tx,6,fun(_,_,_,_,_,_) -> error(unexpected_parent_grant) end}
            ]},
            {imboy_journal, [
                {group_member_status,5,fun
                    (101,<<"tenant">>,3,7,_) -> {ok,{ok,active,1},peer};
                    (101,<<"tenant">>,3,8,_) -> {ok,{ok,active,3},peer}
                end},
                {group_rejoin_context,5,fun(<<"tenant">>,101,3,8,_) ->
                    {ok,{error,group_member_version_mismatch},peer}
                end},
                {rejoin_group,9,fun(<<"tenant">>,101,3,8,2,19,10,
                    {workspace_inviter_replay,7,1,R},_) when R=:=Request ->
                    {ok,{ok,duplicate,<<"receipt">>,<<"c2gctl:101">>,1},peer}
                end}
            ]}
        ],fun() ->
            Options = #{invite_issuer=>7,journal_request_id=>Request},
            ?assertEqual({ok,journal_rejoined},
                group_member_logic:join_group(<<"scan_qr_code">>,8,101,Options)),
            ?assertEqual({error,group_rejoin_intent_conflict},
                group_member_logic:join_group(<<"scan_qr_code">>,8,101,
                    Options#{journal_request_id=><<9:256>>})),
            meck:expect(imboy_journal, group_member_status, fun
                (101,<<"tenant">>,3,7,_) -> {ok,{ok,active,1},peer};
                (101,<<"tenant">>,3,8,_) -> {ok,{ok,active,5},peer}
            end),
            ?assertEqual({error,group_rejoin_intent_conflict},
                group_member_logic:join_group(<<"scan_qr_code">>,8,101,Options)),
            ?assertEqual(1,meck:num_calls(imboy_journal,rejoin_group,9)),
            ?assertEqual(0,meck:num_calls(group_rejoin_intent_repo,stage_tx,4)),
            ?assertEqual(0,meck:num_calls(group_parent_authority_intent_repo,reserve_tx,5)),
            ?assertEqual(0,meck:num_calls(group_parent_authority_intent_repo,stage_tx,6))
        end)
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

%% Execute the production DS and its role=1 query (rather than mocking the DS
%% as ordinary). The active issuer lock can succeed for an owner/admin even
%% when the retained row fails the ordinary rejoin filter.
privileged_self_qr_read_only_test() ->
    check_privileged_qr(7, 4, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer}, ok).
privileged_self_qr_revoked_test() ->
    check_privileged_qr(7, 4, {ok, [#{<<"id">> => 777}]}, {ok, {ok, revoked, 2}, peer},
        {error, invalid_group_invitation}).
privileged_self_qr_absent_test() ->
    check_privileged_qr(7, 4, {ok, [#{<<"id">> => 777}]}, {ok, {ok, absent}, peer},
        {error, invalid_group_invitation}).
privileged_self_qr_later_generation_denied_test() ->
    check_privileged_qr(7, 4, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 2}, peer},
        {error, invalid_group_invitation}).
privileged_self_qr_unavailable_test() ->
    check_privileged_qr(7, 4, {ok, [#{<<"id">> => 777}]}, {error, timeout},
        {error, group_rejoin_unavailable}).
privileged_foreign_qr_keeps_ordinary_fence_test() ->
    check_privileged_qr(8, 4, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer},
        {error, journal_rejoin_requires_ordinary_member}).
privileged_invalid_inviter_denied_before_hint_test() ->
    check_privileged_qr(7, 4, {ok, []}, {ok, {ok, active, 1}, peer},
        {error, invalid_group_invitation}).

privileged_admin_self_qr_read_only_test() ->
    check_privileged_qr(7, 3, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer}, ok).
privileged_vice_owner_self_qr_read_only_test() ->
    check_privileged_qr(7, 5, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer}, ok).
undefined_role_self_qr_denied_test() ->
    check_privileged_qr(7, 0, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer},
        {error, journal_rejoin_requires_ordinary_member}).
guest_self_qr_denied_test() ->
    check_privileged_qr(7, 2, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer},
        {error, journal_rejoin_requires_ordinary_member}).
missing_role_self_qr_denied_test() ->
    check_privileged_qr(7, absent, {ok, [#{<<"id">> => 777}]}, {ok, {ok, active, 1}, peer},
        {error, journal_rejoin_requires_ordinary_member}).

privileged_self_qr_invalid_token_denied_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {config_ds, [{env, 2, fun(jwt_key, <<>>) -> ?KEY end}]},
                {group_member_logic, [
                    {get_group_capacity, 1, fun(_) -> error(unexpected_capacity) end},
                    {join_group, 4, fun(_, _, _, _) -> error(unexpected_join) end}
                ]}
            ],
            fun() ->
                ?assertMatch({error, {403, _}}, group_invite_logic:redeem(7, 101, <<"badtoken">>)),
                ?assertEqual(0, meck:num_calls(group_member_logic, get_group_capacity, 1)),
                ?assertEqual(0, meck:num_calls(group_member_logic, join_group, 4))
            end
        )
    end).

check_privileged_qr(Uid, Role, InviterLock, RaStatus, Expected) ->
    pure_mock_fixture:run(fun() ->
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 2, fun(F, _) ->
                        try F(tx) catch throw:Reason -> {rollback, Reason} end
                    end},
                    {query, 3, fun
                        (tx, <<"SELECT workspace_id FROM \"group\" WHERE id = $1 AND scope = 'workspace'">>, [101]) ->
                            {ok, []};
                        (tx, <<"SELECT role FROM public.group_member WHERE group_id=$1 AND user_id=$2 ",
                            "AND status=1 AND role IN (3,4,5)">>, [101, 7]) ->
                            case Role of
                                R when R =:= 3; R =:= 4; R =:= 5 -> {ok, [#{<<"role">> => R}]};
                                _ -> {ok, []}
                            end;
                        (tx, Sql, [101, Target]) when Target =:= Uid ->
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"gm.role=1">>)),
                            ?assertNotEqual(nomatch, binary:match(Sql, <<"gm.status=1">>)),
                            {ok, []}
                    end}
                ]},
                {workspace_guard, [
                    {ensure_writable_tx, 2, fun(tx, {group, 101}) -> ok end},
                    {abort_on_error, 1, fun(ok) -> ok end}
                ]},
                {micro_community_access_repo, [{lock_group_tx, 2, fun(tx, 101) -> ok end}]},
                {msg_journal_c2g_cutover_repo, [
                    {dissolution_epoch_tx, 2, fun(tx, 101) -> {ok, 3} end}
                ]},
                {group_member_repo, [{lock_inviter_tx, 3, fun(tx, 101, 7) -> InviterLock end}]},
                {micro_community_access_ds, [{eligible_tx, 3, fun(tx, 101, Target) when Target =:= Uid -> true end}]},
                {group_rejoin_intent_repo, [
                    {stage_tx, 4, fun(_, _, _, _) -> error(unexpected_intent) end},
                    {fetch, 2, fun(_, _) -> error(unexpected_fetch) end}
                ]},
                {imboy_journal, [
                    {group_member_status, 5, fun(101, <<"tenant">>, 3, 7, _) -> RaStatus end},
                    {group_rejoin_context, 5, fun(_, _, _, _, _) -> error(unexpected_context) end},
                    {rejoin_group, 9, fun(_, _, _, _, _, _, _, _, _) -> error(unexpected_rejoin) end}
                ]}
            ],
            fun() ->
                Opts = #{invite_issuer => 7, journal_request_id => crypto:hash(sha256, <<"qr">>)},
                ?assertEqual(Expected, group_member_logic:join_group(<<"scan_qr_code">>, Uid, 101, Opts)),
                ?assertEqual(1, meck:num_calls(group_member_repo, lock_inviter_tx, 3)),
                ?assertEqual(0, meck:num_calls(group_rejoin_intent_repo, stage_tx, 4)),
                ?assertEqual(0, meck:num_calls(group_rejoin_intent_repo, fetch, 2)),
                ?assertEqual(0, meck:num_calls(imboy_journal, group_rejoin_context, 5)),
                ?assertEqual(0, meck:num_calls(imboy_journal, rejoin_group, 9)),
                ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
                ExpectedReads = case Uid =:= 7 andalso InviterLock =/= {ok, []} andalso lists:member(Role, [3, 4, 5]) of
                    true -> 1;
                    false -> 0
                end,
                ?assertEqual(ExpectedReads, meck:num_calls(imboy_journal, group_member_status, 5))
            end
        )
    end).
