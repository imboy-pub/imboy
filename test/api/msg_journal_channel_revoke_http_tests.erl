-module(msg_journal_channel_revoke_http_tests).
-include_lib("eunit/include/eunit.hrl").

authenticated_personal_revoke_routes_to_wal_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Req = #{bindings => #{channel_id => <<"11">>, message_id => <<"51">>}},
        Auth = #{current_uid => 17},
        State = #{action => revoke_message, current_uid => 17, journal_http_auth => Auth},
        Proof = #{actor => 17, tenant => <<"tenant">>},
        Fence = {<<"channel-feed-status:11">>, 2, <<"active:personal">>},
        pure_mock_fixture:with_mocks(
            [
                {elib_param, [{post, 1, fun(_) -> #{} end}]},
                {elib_response, [
                    {success, 2, fun(R, #{}) when R =:= Req -> successful_response end}
                ]},
                {msg_journal_ws_session, [{proof, 1, fun(A) when A =:= Auth -> {ok, Proof} end}]},
                {msg_journal_channel_cutover, [
                    {mutation_status_precondition, 1, fun(11) -> {ok, Fence} end}
                ]},
                {msg_journal_channel_feed_writer, [
                    {append_authorized, 6, fun(
                        11,
                        <<"revoke:51">>,
                        #{<<"kind">> := <<"revoke">>, <<"message_id">> := 51, <<"actor_id">> := 17},
                        [F],
                        P,
                        _
                    ) when
                        F =:= Fence, P =:= Proof
                    ->
                        {ok, {ok, committed, <<"id">>, <<"fenced:test">>, 1}, leader}
                    end}
                ]}
            ],
            fun() ->
                ?assertMatch(
                    {ok, successful_response, _}, channel_handler_message:init(Req, State)
                ),
                ?assertEqual(
                    1, meck:num_calls(msg_journal_channel_feed_writer, append_authorized, 6)
                )
            end
        )
    end).

channel_wal_failure_does_not_downgrade_auth_test_() ->
    pure_mock_fixture:isolated(fun channel_wal_failure_does_not_downgrade_auth/0).

channel_wal_failure_does_not_downgrade_auth() ->
    Req = #{
        method => <<"POST">>,
        path => <<"/api/v1/channel/11/message/51/revoke">>,
        bindings => #{channel_id => <<"11">>, message_id => <<"51">>},
        headers => #{<<"authorization">> => <<"fixture">>}
    },
    Env = #{handler_opts => #{action => revoke_message}},
    pure_mock_fixture:with_mocks(
        [
            {config_ds, [{env, 2, fun(api_auth_switch, _) -> <<"off">> end}]},
            {imboy_router, [{open, 0, []}, {option, 0, []}]},
            {auth_ds, [
                {remove_last_forward_slash, 1, fun(Path) -> Path end},
                {verify_sign, 2, fun(R, E) -> {ok, R, E} end},
                {native_journal_identity, 1, fun
                    (<<"fixture">>) -> {ok, #{}};
                    (_) -> {error, 401, <<"unauthorized">>}
                end},
                {condition, 5, fun(_, _, _, R, E) -> {ok, R, E} end}
            ]},
            {elib_response, [
                {error_with_status, 4, fun(R, Status, _, _) -> R#{status => Status} end}
            ]},
            {msg_journal_channel_cutover, [
                {ownership_precondition, 1, {error, unavailable}},
                {mutation_status_precondition, 1, {error, unavailable}}
            ]}
        ],
        fun() ->
            {stop, #{status := 503}} = auth_middleware_api_v1:execute(Req, Env),
            ok = meck:expect(msg_journal_channel_cutover, ownership_precondition, 1, {ok, fence}),
            {stop, #{status := 503}} = auth_middleware_api_v1:execute(Req, Env),
            ok = meck:expect(
                msg_journal_channel_cutover,
                mutation_status_precondition,
                1,
                {error, channel_parent_authority_required}
            ),
            {stop, #{status := 403}} = auth_middleware_api_v1:execute(Req, Env),
            {stop, #{status := 401}} = auth_middleware_api_v1:execute(
                Req#{headers := #{<<"authorization">> => <<"invalid">>}}, Env
            ),
            ok = meck:expect(
                msg_journal_channel_cutover,
                mutation_status_precondition,
                1,
                {error, channel_feed_inactive}
            ),
            {stop, #{status := 409}} = auth_middleware_api_v1:execute(Req, Env),
            ?assertEqual(0, meck:num_calls(auth_ds, condition, 5)),
            ok = meck:expect(
                msg_journal_channel_cutover,
                ownership_precondition,
                1,
                {error, channel_feed_not_owned}
            ),
            {ok, Req, Env} = auth_middleware_api_v1:execute(Req, Env),
            ?assertEqual(1, meck:num_calls(auth_ds, condition, 5))
        end
    ).
