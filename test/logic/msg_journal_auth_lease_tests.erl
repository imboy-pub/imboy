-module(msg_journal_auth_lease_tests).
-include_lib("eunit/include/eunit.hrl").

clock_bounds_test() ->
    Claims = #{
        proof => #{issued_at_ms => 1000, expires_at_ms => 2000},
        access_expires_at => 2,
        until_mono => -100
    },
    ?assertEqual(ok, msg_journal_auth_lease:check_time(Claims, 1000, -1000)),
    ?assertError({deny, expired}, msg_journal_auth_lease:check_time(Claims, 999, -1000)),
    ?assertError({deny, expired}, msg_journal_auth_lease:check_time(Claims, 2000, -500)),
    %% Even a wall clock rolled back to the very first valid millisecond cannot extend it.
    ?assertError({deny, expired}, msg_journal_auth_lease:check_time(Claims, 1000, -100)).

long_grant_ra_window_test() ->
    Start = 1000000,
    End = Start + 3600000,
    Grant = #{
        aud => session,
        tenant => <<"T">>,
        actor => 17,
        device => <<"D">>,
        session => <<"S">>,
        versions => #{actor => 1, device => 1, session => 1},
        issued_at_ms => Start,
        expires_at_ms => End
    },
    Device = {device, <<"T">>, 17, <<"D">>},
    Fences = #{
        {user, <<"T">>, 17} => {1, active},
        Device => {1, active},
        {session, <<"T">>, 17, <<"S">>} => {1, active}
    },
    Active = #{lease_fences => Fences},
    Revoked = #{lease_fences => Fences#{Device => {2, revoked}}},
    Claims = #{proof => Grant, access_expires_at => End div 1000, until_mono => 3600000},
    lists:foreach(
        fun(Age) ->
            Now = Start + Age,
            ?assertEqual(ok, msg_journal_auth_lease:check_time(Claims, Now, Age)),
            Proof = msg_journal_auth_lease:ra_proof(Grant, Now),
            #{issued_at_ms := I, expires_at_ms := E} = Proof,
            ?assert(I >= Start andalso I =< Now),
            ?assert(E > Now andalso E =< End andalso E - I =< 2040000),
            %% Journal machine v59 is the version that accepts the 2040 s
            %% Ra proof window this helper now produces.
            Meta = #{system_time => Now, machine_version => 59},
            ?assertEqual(ok, imboy_journal_lease:check(session, Proof, Meta, Active)),
            ?assertEqual(
                {error, lease_fence_mismatch},
                imboy_journal_lease:check(session, Proof, Meta, Revoked)
            ),
            ?assertEqual(
                {error, lease_expired},
                imboy_journal_lease:check(session, Proof, Meta#{system_time := End}, Active)
            )
        end,
        [0, 1200000, 1799999, 1800000, 2039999, 2040000, 3000000, 3599999]
    ),
    ?assertError({deny, expired}, msg_journal_auth_lease:check_time(Claims, End, 3599999)).

version_and_signature_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun version_and_signature/0) end}.

version_and_signature() ->
    V = #{actor => 1, device => 2, session => 3},
    P = ordinary_session,
    %% required 档位的租约判定以 e2ee 已编译进构建为前提（本仓 CI 构建未编译 e2ee）；
    %% 纯桩 VM 里策略快照不可得，按"快照不可用保持原判定"桩死。
    FeatureNames = imboy_feature:feature_names(),
    Mocks = [
        {imboy_feature, [
            {compiled, 1, fun(_) -> true end},
            {feature_names, 0, fun() -> FeatureNames end}
        ]},
        {config_ds, [
            {cached_policy_values, 0, fun() -> {error, policy_snapshot_unavailable} end},
            {frozen_policy_context, 0, fun() -> undefined end},
            {frozen_policy_binding_current, 1, fun(_) -> false end},
            %% env/2 与真实实现同语义：签发密钥 jwt_key 由本用例经 application env 提供
            {env, 2, fun(Attr, Default) ->
                case application:get_env(imboy, Attr) of
                    {ok, Value} -> Value;
                    _ -> Default
                end
            end},
            {get, 2, fun(_, Default) -> Default end}
        ]},
        {msg_journal_lease_repo, [
            {read, 5, fun(_, _, _, _, _) ->
                {ok, #{now_ms => erlang:system_time(millisecond)}}
            end}
        ]},
        {imboy_journal, [
            {check_session_lease, 2, fun
                (#{versions := VV, issued_at_ms := I, expires_at_ms := E}, _) when
                    VV =:= V, E - I =< 2040000
                ->
                    {ok, ok, leader};
                (_, _) ->
                    {ok, {error, lease_fence_mismatch}, leader}
            end},
            {ensure_lease_versions, 3, fun(session, #{actor := 17}, _) ->
                {ok, {ok, V}, leader}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        State = #{
            current_uid => 17,
            auth_did => <<"did">>,
            journal_session_id => binary:copy(<<"a">>, 64),
            token_type => <<"tk">>,
            session_epoch => 2,
            token_expire_at => erlang:system_time(second) + 60
        },
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:unset_env(imboy, journal_lease_tenant),
        ?assertEqual(
            {error, tenant_unavailable},
            msg_journal_auth_lease:issue(State#{tenant => <<"forged">>}, P, 30, 5000)
        ),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        {ok, L = {Claims, Mac}} = msg_journal_auth_lease:issue(State, P, 1800, 5000),
        {ok, Proof} = msg_journal_auth_lease:verify(L, State, P),
        ?assertEqual(maps:get(token_expire_at, State) * 1000, maps:get(expires_at_ms, Proof)),
        ?assertEqual(V, maps:get(versions, Proof)),
        LongState = State#{token_expire_at => erlang:system_time(second) + 37000},
        lists:foreach(
            fun(Ttl) ->
                {ok, LongLease = {#{proof := Grant}, _}} =
                    msg_journal_auth_lease:issue(LongState, P, Ttl, 5000),
                {ok, Slice} = msg_journal_auth_lease:verify(LongLease, LongState, P),
                Start = maps:get(issued_at_ms, Grant),
                ?assertEqual(Start + Ttl * 1000, maps:get(expires_at_ms, Grant)),
                ?assertEqual(Start + min(Ttl, 2040) * 1000, maps:get(expires_at_ms, Slice)),
                ?assertEqual(V, maps:get(versions, Slice))
            end,
            [600, 3600, 7200, 36000]
        ),
        %% Boundary guards (T2 G4, 2026-12-08): TTL above the 36000s grant cap
        %% and non-positive TTL are invalid requests, never partial grants.
        ?assertEqual(
            {error, invalid_request},
            msg_journal_auth_lease:issue(LongState, P, 36001, 5000)
        ),
        ?assertEqual(
            {error, invalid_request},
            msg_journal_auth_lease:issue(LongState, P, 0, 5000)
        ),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:verify(L, State, {ordinary_c2c_text, 18})
        ),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:verify(L, State#{session_epoch => 3}, P)
        ),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:issue(State, P, V#{device => 4}, 1800, 5000)
        ),
        ?assertEqual(
            {error, invalid_signature},
            msg_journal_auth_lease:verify({Claims#{until_mono => 0}, Mac}, State, P)
        ),
        ?assertEqual(
            {error, plaintext_policy_unavailable},
            msg_journal_auth_lease:verify(L, State, ordinary_group_text)
        ),
        meck:expect(msg_journal_lease_repo, read, fun(_, _, _, _, _) ->
            {ok, #{
                now_ms => erlang:system_time(millisecond),
                group_policy_frozen => true,
                profile => [],
                capabilities => [
                    <<"{\"storage_mode\":\"archived\",\"e2ee_mode\":\"required\"}">>
                ]
            }}
        end),
        {ok, EncryptedSession} = msg_journal_auth_lease:issue(State, P, 30, 5000),
        ?assertMatch({ok, _}, msg_journal_auth_lease:verify(EncryptedSession, State, P)),
        ?assertEqual(
            {error, plaintext_forbidden},
            msg_journal_auth_lease:verify(EncryptedSession, State, ordinary_group_text)
        ),
        meck:expect(msg_journal_lease_repo, read, fun(_, _, _, _, _) ->
            {ok, #{
                now_ms => erlang:system_time(millisecond),
                group_policy_frozen => true,
                profile => [],
                capabilities => [
                    <<"{\"storage_mode\":\"archived\",\"e2ee_mode\":\"disabled\"}">>
                ]
            }}
        end),
        {ok, PlainSession} = msg_journal_auth_lease:issue(State, P, 30, 5000),
        ?assertMatch(
            {ok, _}, msg_journal_auth_lease:verify(PlainSession, State, ordinary_group_text)
        ),
        %% A genuine immutable group policy reissued from PG after peer loss
        %% must permit plaintext even when the ordinary replicated cache is dirty.
        meck:expect(config_ds, cached_policy_values, fun() -> {error, policy_snapshot_dirty} end),
        ?assertEqual({error, plaintext_forbidden},
            msg_journal_auth_lease:verify(PlainSession, State, ordinary_group_text)),
        Context = #{boot => test_boot, generation => 6, authority => <<0:256>>},
        meck:expect(config_ds, frozen_policy_context, fun() -> Context end),
        meck:expect(config_ds, frozen_policy_binding_current, fun(B) -> B =:= Context end),
        {ok, RecoveredSession} = msg_journal_auth_lease:issue(State, P, 30, 5000),
        ?assertMatch({ok, _}, msg_journal_auth_lease:verify(RecoveredSession, State, ordinary_group_text)),
        {RecoveredClaims, RecoveredMac} = RecoveredSession,
        RecoveredPolicy = maps:get(policy, RecoveredClaims),
        ?assertEqual(Context, maps:get(frozen_policy_binding, RecoveredPolicy)),
        Forged = RecoveredClaims#{policy := RecoveredPolicy#{frozen_policy_binding :=
            Context#{generation := 7}}},
        ?assertEqual({error, invalid_signature},
            msg_journal_auth_lease:verify({Forged, RecoveredMac}, State, ordinary_group_text)),
        meck:expect(config_ds, frozen_policy_binding_current, fun(_) -> false end),
        ?assertEqual({error, plaintext_forbidden},
            msg_journal_auth_lease:verify(RecoveredSession, State, ordinary_group_text)),
        meck:expect(msg_journal_lease_repo, read, 5, {error, unavailable}),
        %% Existing valid frozen proof remains usable during PG outage; a
        %% fresh grant cannot infer the authority from that prior session.
        meck:expect(config_ds, frozen_policy_binding_current, fun(B) -> B =:= Context end),
        ?assertMatch({ok, _}, msg_journal_auth_lease:verify(RecoveredSession, State, ordinary_group_text)),
        ?assertEqual(
            {error, lease_storage_unavailable}, msg_journal_auth_lease:issue(State, P, 30, 5000)
        ),
        meck:expect(msg_journal_lease_repo, read, 5, {error, denied}),
        ?assertEqual({error, denied}, msg_journal_auth_lease:issue(State, P, 30, 5000)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"other">>}),
        ?assertMatch({error, _}, msg_journal_auth_lease:verify(L, State, P))
    end).

%% Independent personal peer lease read; a group signature is not source
%% material for the C2C lease. The primary PG query returns its own durable
%% global policy freeze fact together with the peer authorization fields.
frozen_c2c_peer_recovery_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun frozen_c2c_peer_recovery/0) end}.

frozen_c2c_peer_recovery() ->
    V = #{actor => 1, device => 2, session => 3, subject => 4, forward => 5, reverse => 6},
    Context = #{boot => test_boot, generation => 42, authority => <<42:256>>},
    Facts = fun(Frozen, Modes) -> #{now_ms => erlang:system_time(millisecond),
        group_policy_frozen => Frozen, profile => [], capabilities => [jsone:encode(Modes)]} end,
    Optional = #{storage_mode => archived, e2ee_mode => optional},
    Mocks = [
        {config_ds, [
            {cached_policy_values, 0, fun() -> {error, policy_snapshot_dirty} end},
            {frozen_policy_context, 0, fun() -> Context end},
            {frozen_policy_binding_current, 1, fun(B) -> B =:= Context end},
            {env, 2, fun(Attr, Default) -> application:get_env(imboy, Attr, Default) end}
        ]},
        {msg_journal_lease_repo, [
            {read, 5, fun(17, <<"did">>, 2, 18, _) -> {ok, Facts(true, Optional)} end}
        ]},
        {imboy_journal, [
            {ensure_lease_versions, 3, fun(c2c_send, #{actor := 17, subject := 18}, _) ->
                {ok, {ok, V}, leader}
            end},
            {check_c2c_lease, 2, fun(#{versions := VV}, _) when VV =:= V -> {ok, ok, leader} end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        State = #{current_uid => 17, auth_did => <<"did">>,
            journal_session_id => binary:copy(<<"a">>, 64), token_type => <<"tk">>,
            session_epoch => 2, token_expire_at => erlang:system_time(second) + 60},
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        Purpose = {ordinary_c2c_text, 18},
        %% Before the fix this independently authoritative fresh lease is
        %% rejected policy_violation during partial peer membership.
        {ok, Lease = {Claims, Mac}} = msg_journal_auth_lease:issue(State, Purpose, 30, 5000),
        ?assertMatch({ok, #{actor := 17, subject := 18, versions := V}},
            msg_journal_auth_lease:verify(Lease, State, Purpose)),
        Policy = maps:get(policy, Claims),
        ?assertEqual(18, maps:get(c2c_policy_frozen, Policy)),
        ?assertEqual(Context, maps:get(frozen_policy_binding, Policy)),
        ?assertNot(maps:is_key(group_policy_frozen, Policy)),
        ?assertMatch({error, _}, msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, 19})),
        ?assertMatch({error, _}, msg_journal_auth_lease:verify(Lease, State, ordinary_group_text)),
        ?assertMatch({error, _}, msg_journal_auth_lease:verify(Lease, State, {organization_direct_text, 99, 18})),
        ?assertMatch({error, _}, msg_journal_auth_lease:verify(Lease, State#{auth_did => <<"other">>}, Purpose)),
        ?assertEqual({error, invalid_signature}, msg_journal_auth_lease:verify(
            {Claims#{policy := Policy#{c2c_policy_frozen := 19}}, Mac}, State, Purpose)),
        ?assertEqual({error, invalid_signature}, msg_journal_auth_lease:verify(
            {Claims#{policy := Policy#{frozen_policy_binding := Context#{generation := 43}}}, Mac}, State, Purpose)),
        meck:expect(config_ds, frozen_policy_binding_current, fun(_) -> false end),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:verify(Lease, State, Purpose)),
        meck:expect(config_ds, frozen_policy_binding_current, fun(B) -> B =:= Context end),
        application:set_env(imboy, capabilities, #{e2ee_mode => invalid}),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:verify(Lease, State, Purpose)),
        application:unset_env(imboy, capabilities),
        meck:expect(config_ds, cached_policy_values, fun() ->
            {ok, #{<<"capabilities">> => #{<<"e2ee_mode">> => <<"required">>}}}
        end),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:verify(Lease, State, Purpose)),
        meck:expect(config_ds, cached_policy_values, fun() -> {error, policy_snapshot_dirty} end),
        meck:expect(msg_journal_lease_repo, read, 5, {error, unavailable}),
        ?assertMatch({ok, _}, msg_journal_auth_lease:verify(Lease, State, Purpose)),
        ?assertEqual({error, lease_storage_unavailable}, msg_journal_auth_lease:issue(State, Purpose, 30, 5000)),
        meck:expect(msg_journal_lease_repo, read, fun(17, <<"did">>, 2, 18, _) ->
            {ok, Facts(true, #{storage_mode => archived, e2ee_mode => required})} end),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:issue(State, Purpose, 30, 5000)),
        meck:expect(msg_journal_lease_repo, read, fun(17, <<"did">>, 2, 18, _) ->
            {ok, Facts(true, Optional)} end),
        meck:expect(config_ds, frozen_policy_context, fun() -> undefined end),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:issue(State, Purpose, 30, 5000)),
        meck:expect(config_ds, frozen_policy_context, fun() -> Context end),
        meck:expect(msg_journal_lease_repo, read, fun(17, <<"did">>, 2, 18, _) ->
            {ok, Facts(false, Optional)} end),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:issue(State, Purpose, 30, 5000)),
        meck:expect(config_ds, cached_policy_values, fun() -> {error, policy_snapshot_unavailable} end),
        {ok, Legacy = {LegacyClaims, _}} = msg_journal_auth_lease:issue(State, Purpose, 30, 5000),
        ?assertNot(maps:is_key(frozen_policy_binding, maps:get(policy, LegacyClaims))),
        ?assertMatch({ok, _}, msg_journal_auth_lease:verify(Legacy, State, Purpose)),
        meck:expect(config_ds, cached_policy_values, fun() -> {error, policy_snapshot_dirty} end),
        ?assertEqual({error, plaintext_forbidden}, msg_journal_auth_lease:verify(Legacy, State, Purpose))
    end).

webrtc_call_binding_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun webrtc_call_binding/0) end}.

webrtc_call_binding() ->
    Versions = #{actor => 1, device => 2, session => 3, subject => 4, forward => 5, reverse => 6},
    Mocks = [
        {msg_journal_lease_repo, [
            {read_rtc, 5, fun(17, <<"did">>, 2, 18, _) ->
                {ok, #{
                    now_ms => erlang:system_time(millisecond),
                    profile => [],
                    capabilities => [],
                    features => [<<"{\"rtc\":true}">>]
                }}
            end}
        ]},
        {imboy_journal, [
            {ensure_lease_versions, 3, fun(c2c_send, #{actor := 17, subject := 18}, _) ->
                {ok, {ok, Versions}, leader}
            end},
            {check_c2c_lease, 2, fun(#{versions := V}, _) when V =:= Versions -> {ok, ok, leader}
            end}
        ]},
        {imboy_policy, [{lease_rtc_enabled, 3, fun(_, _, #{<<"rtc">> := Enabled}) -> Enabled end}]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        State = #{
            current_uid => 17,
            auth_did => <<"did">>,
            journal_session_id => binary:copy(<<"a">>, 64),
            token_type => <<"tk">>,
            session_epoch => 2,
            token_expire_at => erlang:system_time(second) + 60
        },
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        Purpose = {webrtc, 18, <<"call-one">>},
        {ok, Lease} = msg_journal_auth_lease:issue(State, Purpose, 30, 5000),
        ?assertMatch({ok, #{subject := 18}}, msg_journal_auth_lease:verify(Lease, State, Purpose)),
        ?assertEqual(
            {error, invalid_scope},
            msg_journal_auth_lease:verify(Lease, State, {webrtc, 18, <<"call-two">>})
        ),
        ?assertMatch(
            {error, _}, msg_journal_auth_lease:verify(Lease, State, {webrtc, 19, <<"call-one">>})
        ),
        ?assertMatch(
            {error, _},
            msg_journal_auth_lease:verify(Lease, State#{auth_did => <<"other">>}, Purpose)
        ),
        ?assertEqual(
            {error, invalid_scope},
            msg_journal_auth_lease:verify(Lease, State, {ordinary_c2c_text, 18})
        ),
        Allowed =
            {ok, #{
                now_ms => erlang:system_time(millisecond),
                profile => [],
                capabilities => [],
                features => [<<"{\"rtc\":true}">>]
            }},
        ok = meck:expect(msg_journal_lease_repo, read_rtc, 5, meck:seq([Allowed, {error, denied}])),
        ?assertEqual({error, denied}, msg_journal_auth_lease:issue(State, Purpose, 30, 5000)),
        ok = meck:expect(msg_journal_lease_repo, read_rtc, 5, fun(_, _, _, _, _) ->
            {ok, #{
                now_ms => erlang:system_time(millisecond),
                profile => [],
                capabilities => [],
                features => [<<"{\"rtc\":false}">>]
            }}
        end),
        ?assertEqual(
            {error, rtc_unavailable}, msg_journal_auth_lease:issue(State, Purpose, 30, 5000)
        )
    end).

%% F-7 修复验证: features=[]（config 表无 features 行）不再落入
%% #{rtc => false} catch-all，而是走 setting([], features, #{}) →
%% application env 缺省策略（与 encryption_modes/1 同源）。
webrtc_empty_features_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun webrtc_empty_features/0) end}.

webrtc_empty_features() ->
    Versions = #{actor => 1, device => 2, session => 3, subject => 4, forward => 5, reverse => 6},
    State = #{
        current_uid => 17,
        auth_did => <<"did">>,
        journal_session_id => binary:copy(<<"a">>, 64),
        token_type => <<"tk">>,
        session_epoch => 2,
        token_expire_at => erlang:system_time(second) + 60
    },
    Purpose = {webrtc, 18, <<"call-empty-features">>},
    application:set_env(imboy, features, #{<<"rtc">> => true}),
    Mocks = [
        {msg_journal_lease_repo, [
            {read_rtc, 5, fun(17, <<"did">>, 2, 18, _) ->
                {ok, #{
                    now_ms => erlang:system_time(millisecond),
                    profile => [],
                    capabilities => [],
                    features => []
                }}
            end}
        ]},
        {imboy_journal, [
            {ensure_lease_versions, 3, fun(c2c_send, #{actor := 17, subject := 18}, _) ->
                {ok, {ok, Versions}, leader}
            end},
            {check_c2c_lease, 2, fun(#{versions := V}, _) when V =:= Versions -> {ok, ok, leader}
            end}
        ]},
        {imboy_policy, [{lease_rtc_enabled, 3, fun(_, _, #{<<"rtc">> := Enabled}) -> Enabled end}]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        {ok, Lease} = msg_journal_auth_lease:issue(State, Purpose, 30, 5000),
        ?assertMatch({ok, #{subject := 18}}, msg_journal_auth_lease:verify(Lease, State, Purpose)),
        %% features=[] + app env features=#{rtc=>true} → 缺省 rtc=true → 通过
        ?assertMatch({ok, _}, msg_journal_auth_lease:verify(Lease, State, Purpose))
    end),
    %% 清理 app env 避免影响后续测试
    application:unset_env(imboy, features).

webrtc_features_missing_row_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun webrtc_features_missing_row/0) end}.

webrtc_features_missing_row() ->
    Versions = #{actor => 1, device => 2, session => 3, subject => 4, forward => 5, reverse => 6},
    State = #{
        current_uid => 17,
        auth_did => <<"did">>,
        journal_session_id => binary:copy(<<"a">>, 64),
        token_type => <<"tk">>,
        session_epoch => 2,
        token_expire_at => erlang:system_time(second) + 60
    },
    Purpose = {webrtc, 18, <<"call-missing-row">>},
    Mocks = [
        {msg_journal_lease_repo, [
            {read_rtc, 5, fun(17, <<"did">>, 2, 18, _) ->
                {ok, #{
                    now_ms => erlang:system_time(millisecond),
                    profile => [],
                    capabilities => [],
                    features => []
                }}
            end}
        ]},
        {imboy_journal, [
            {ensure_lease_versions, 3, fun(c2c_send, #{actor := 17, subject := 18}, _) ->
                {ok, {ok, Versions}, leader}
            end},
            {check_c2c_lease, 2, fun(#{versions := V}, _) when V =:= Versions -> {ok, ok, leader}
            end}
        ]},
        {imboy_policy, [{lease_rtc_enabled, 3, fun(_, _, _) -> true end}]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        application:unset_env(imboy, features),
        {ok, Lease} = msg_journal_auth_lease:issue(State, Purpose, 30, 5000),
        ?assertMatch({ok, #{subject := 18}}, msg_journal_auth_lease:verify(Lease, State, Purpose))
    end),
    application:unset_env(imboy, features).

web_c2c_receive_lease_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun web_c2c_receive_lease/0) end}.

web_c2c_receive_lease() ->
    V = #{actor => 1, device => 2, session => 3},
    Facts = fun(17, <<"web-did">>, 2, 456, _) ->
        {ok, #{now_ms => erlang:system_time(millisecond)}}
    end,
    Mocks = [
        {msg_journal_lease_repo, [{read_web_session, 5, Facts}]},
        {imboy_journal, [
            {ensure_lease_versions, 3, {ok, {ok, V}, leader}},
            {check_session_lease, 2, {ok, ok, leader}}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
        State = #{
            surface => web_human,
            jwt_purpose => web_human,
            web_auth => ws,
            current_uid => 17,
            current_did => <<"web-did">>,
            auth_did => <<"web-did">>,
            device_session_id => 456,
            token_type => <<"tk">>,
            session_epoch => 2,
            journal_session_id => binary:copy(<<"a">>, 64),
            token_expire_at => erlang:system_time(second) + 60
        },
        Purpose = web_c2c_receive,
        {ok, Lease} = msg_journal_auth_lease:issue(State, Purpose, 3600, 5000),
        {ok, #{aud := session, expires_at_ms := Exp}} =
            msg_journal_auth_lease:verify(Lease, State, Purpose),
        ?assertEqual(maps:get(token_expire_at, State) * 1000, Exp),
        ?assertEqual(
            {error, invalid_scope},
            msg_journal_auth_lease:verify(
                Lease, State#{device_session_id => 457}, Purpose
            )
        ),
        ?assertMatch(
            {error, _},
            msg_journal_auth_lease:verify(
                Lease, State#{session_epoch => 3}, Purpose
            )
        ),
        ?assertEqual(
            {error, invalid_session},
            msg_journal_auth_lease:issue(
                State#{surface => native}, Purpose, 3600, 5000
            )
        ),
        ?assertEqual(
            {error, invalid_session},
            msg_journal_auth_lease:issue(
                State, {ordinary_c2c_text, 18}, 3600, 5000
            )
        ),
        ?assertEqual(
            {error, invalid_session},
            msg_journal_auth_lease:verify(
                Lease, State, {webrtc, 18, <<"call">>}
            )
        ),
        ?assertEqual(2, meck:num_calls(msg_journal_lease_repo, read_web_session, '_')),
        meck:expect(
            msg_journal_lease_repo,
            read_web_session,
            5,
            meck:seq([Facts(17, <<"web-did">>, 2, 456, 0), {error, denied}])
        ),
        ?assertEqual({error, denied}, msg_journal_auth_lease:issue(State, Purpose, 3600, 5000))
    end).

%% PG30 W-1（IMBOY-PG30-RELEASE-REKEY-20261215）回归：停库冷重连降级签发。
%% Ra fence 全 active（= 该会话曾通过 PG 校验签发过）→ 凭当前版本受限重签；
%% 任一 fence revoked/缺失（含全新会话）→ lease_fence_mismatch → denied；
%% wal-owner/transport 异常 → lease_storage_unavailable。撤权永不复活。
issue_restricted_offline_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun issue_restricted_offline_case/0) end}.

issue_restricted_offline_case() ->
    Versions = #{actor => 3, device => 5, session => 7},
    State = #{
        current_uid => 17,
        auth_did => <<"did">>,
        journal_session_id => binary:copy(<<"a">>, 64),
        token_type => <<"tk">>,
        session_epoch => 2,
        token_expire_at => erlang:system_time(second) + 60,
        surface => native
    },
    application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    Mocks = [
        {imboy_journal, [
            {current_lease_versions, 3,
                meck:seq([
                    {ok, {ok, Versions}, leader},
                    {ok, {error, lease_fence_mismatch}, leader},
                    {ok, {error, unavailable}, leader},
                    {error, timeout}
                ])},
            {check_session_lease, 2, fun(#{versions := V}, _) when V =:= Versions ->
                {ok, ok, leader}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        {ok, {Claims, _Signature}} = msg_journal_auth_lease:issue_restricted_offline(
            State, 2040, 5000
        ),
        #{versions := Versions} = maps:get(proof, Claims),
        ?assertEqual(undefined, maps:get(policy, Claims)),
        ?assertEqual(
            {error, denied},
            msg_journal_auth_lease:issue_restricted_offline(State, 2040, 5000)
        ),
        ?assertEqual(
            {error, lease_storage_unavailable},
            msg_journal_auth_lease:issue_restricted_offline(State, 2040, 5000)
        ),
        ?assertEqual(
            {error, lease_storage_unavailable},
            msg_journal_auth_lease:issue_restricted_offline(State, 2040, 5000)
        )
    end).

%% web_human 会话冷重连：purpose 取 web_c2c_receive（否则 identity/2 以
%% invalid_session 拒绝，web_reconnect 在停库冷节点上恒 503）。
issue_restricted_offline_web_human_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun issue_restricted_offline_web_human_case/0) end}.

issue_restricted_offline_web_human_case() ->
    Versions = #{actor => 3, device => 5, session => 7},
    WebState = #{
        current_uid => 17,
        auth_did => <<"did">>,
        current_did => <<"did">>,
        device_session_id => 42,
        journal_session_id => binary:copy(<<"b">>, 64),
        token_type => <<"tk">>,
        session_epoch => 2,
        token_expire_at => erlang:system_time(second) + 60,
        surface => web_human,
        jwt_purpose => web_human,
        web_auth => ws
    },
    application:set_env(imboy, jwt_key, crypto:strong_rand_bytes(32)),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"T">>}),
    Mocks = [
        {imboy_journal, [
            {current_lease_versions, 3, {ok, {ok, Versions}, leader}},
            {check_session_lease, 2, fun(#{versions := V}, _) when V =:= Versions ->
                {ok, ok, leader}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        {ok, {Claims, _Signature}} = msg_journal_auth_lease:issue_restricted_offline(
            WebState, 2040, 5000
        ),
        ?assertEqual({web_c2c_receive, 42}, maps:get(binding, Claims)),
        ?assertEqual(undefined, maps:get(policy, Claims)),
        ?assertMatch(#{versions := Versions}, maps:get(proof, Claims))
    end).
