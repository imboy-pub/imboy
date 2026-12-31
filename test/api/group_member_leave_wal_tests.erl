-module(group_member_leave_wal_tests).
-include_lib("eunit/include/eunit.hrl").

-define(NOTICE, <<"s2cnotice:0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF">>).

peer_leave_get_test() ->
    pure_mock_fixture:run(fun peer_leave_get_case/0).

peer_leave_get_case() ->
    pure_mock_fixture:with_mocks(peer_mocks(), fun() ->
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
        Query =
            <<"notice_id=", (?NOTICE)/binary,
                "&gid=42&leave_uid=72&leave_epoch=1&leave_version=2">>,
        Req = (request([71]))#{method := <<"GET">>, qs => Query},
        Headers = maps:get(headers, Req),
        {stop, #{status := 902}} = authorize(Req#{unsigned => true}),
        {stop, #{status := 401}} = authorize(Req#{headers := Headers#{<<"did">> := <<"other">>}}),
        {ok, Req, #{handler_opts := Bound}} = authorize(Req),
        {ok,
            #{
                status := 200,
                resp_headers := #{<<"cache-control">> := <<"no-store">>},
                payload := #{<<"current">> := true, <<"journal_member_version">> := <<"3">>}
            },
            _} =
            group_member_handler:init(Req, Bound),
        ?assertEqual(1, meck:num_calls(imboy_journal, check_session_lease, 2)),
        check_invalid_queries(Query, Req, Bound),
        check_status_results(Req, Bound),
        application:unset_env(imboy, journal_lease_tenant),
        {stop, #{status := 503}} = authorize(Req),
        ?assertEqual(0, meck:num_calls(auth_ds, condition, 5)),
        ?assertEqual(0, meck:num_calls(elib_param, post, 1)),
        ?assertEqual(0, meck:num_calls(imboy_journal, leave_group, 5)),
        ?assertEqual(0, meck:num_calls(group_member_logic, leave, 3))
    end).

check_invalid_queries(Query, Req, Bound) ->
    lists:foreach(
        fun(Bad) ->
            {ok, #{status := 400}, _} = group_member_handler:init(Req#{qs := Bad}, Bound)
        end,
        [
            <<>>,
            <<Query/binary, "&gid=42">>,
            binary:replace(Query, <<"gid=42">>, <<"leave_uid=72">>),
            binary:replace(Query, <<"42">>, <<"42.6">>),
            binary:replace(Query, <<"ABC">>, <<"XYZ">>),
            binary:replace(Query, <<"version=2">>, <<"version=1">>)
        ]
    ),
    {ok, #{status := 405}, _} = group_member_handler:init(Req#{method := <<"PUT">>}, Bound),
    {ok, #{status := 503}, _} = group_member_handler:init(
        Req, maps:remove(journal_http_auth, Bound)
    ),
    {ok, #{status := 503}, _} = group_member_handler:init(Req, Bound#{current_did := <<"other">>}),
    {ok, #{status := 503}, _} = group_member_handler:init(Req, Bound#{current_uid := 72}),
    ?assertEqual(1, meck:num_calls(imboy_journal, peer_leave_status, 8)).

check_status_results(Req, Bound) ->
    ok = meck:expect(imboy_journal, peer_leave_status, 8, {ok, {ok, false}, leader}),
    {ok, #{status := 200, payload := Body}, _} = group_member_handler:init(Req, Bound),
    ?assertEqual(#{<<"current">> => false}, Body),
    ok = meck:expect(imboy_journal, peer_leave_status, 8, {ok, {error, denied}, leader}),
    {ok, #{status := 503}, _} = group_member_handler:init(Req, Bound),
    ok = meck:expect(imboy_journal, peer_leave_status, 8, {ok, {ok, 3}, leader}),
    ok = meck:expect(imboy_journal, check_session_lease, 2, {ok, {error, revoked}, leader}),
    {ok, #{status := 503}, _} = group_member_handler:init(Req, Bound).

peer_mocks() ->
    Proof = #{actor => 71, device => <<"did-71">>, tenant => <<"fixture">>},
    Base = lists:keydelete(msg_journal_c2g_leave, 1, mocks()),
    {msg_journal_ws_session, Sessions} = lists:keyfind(msg_journal_ws_session, 1, Base),
    Journal =
        {imboy_journal, [
            {peer_leave_status, 8, fun(?NOTICE, <<"fixture">>, 71, 42, 1, 72, 2, _) ->
                {ok, {ok, 3}, leader}
            end},
            {check_session_lease, 2, fun(P, _) when P =:= Proof -> {ok, ok, leader} end}
        ]},
    [
        Journal
        | lists:keyreplace(
            msg_journal_ws_session,
            1,
            Base,
            {msg_journal_ws_session, [
                {proof, 1, {ok, Proof}},
                {same_authority, 2, fun(A, B) -> A =:= B end}
                | Sessions
            ]}
        )
    ].

self_leave_only_test() ->
    pure_mock_fixture:run(fun self_leave_only_case/0).

self_leave_only_case() ->
    pure_mock_fixture:with_mocks(mocks(), fun() ->
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
        Req = request([<<"71">>]),
        Headers = maps:get(headers, Req),
        {stop, #{status := 902}} = authorize(Req#{unsigned => true}),
        {stop, #{status := 401}} = authorize(Req#{headers := Headers#{<<"did">> := <<"other">>}}),
        ?assertEqual(0, meck:num_calls(msg_journal_ws_session, authorize_http, 1)),
        {stop, #{status := 503}} = authorize(Req#{
            headers := Headers#{<<"authorization">> := <<"revoked">>}
        }),
        {ok, Req, #{handler_opts := Bound}} = authorize(Req),
        {ok, #{status := 200}, _} = group_member_handler:init(Req, Bound),
        {ok, _, #{handler_opts := Bound}} = authorize(request([71])),
        ?assertEqual(0, meck:num_calls(auth_ds, condition, 5)),
        ?assertEqual(1, meck:num_calls(msg_journal_c2g_leave, route, 4)),
        check_kicks(Bound)
    end).

check_kicks(Bound) ->
    lists:foreach(
        fun(Uids) ->
            Req = request(Uids),
            {ok, Req, #{handler_opts := Ordinary}} = authorize(Req),
            ?assertNot(maps:is_key(journal_http_auth, Ordinary)),
            {ok, #{status := 503}, _} = group_member_handler:init(Req, Bound)
        end,
        [[72], [72, 73], [71, 72], [71, 71], [], <<"71">>]
    ),
    ?assertEqual(6, meck:num_calls(auth_ds, condition, 5)),
    ?assertEqual(0, meck:num_calls(group_member_logic, leave, 3)),
    Kick = request([72]),
    {ok, Kick, #{handler_opts := State}} = authorize(Kick),
    lists:foreach(
        fun(Bad) ->
            ?assertEqual(0, group_member_handler:leave_id(Bad)),
            {ok, #{status := 503}, _} = group_member_handler:init(request([72, Bad]), State)
        end,
        [<<"42.6">>, 42.6, <<"+42">>, <<"042">>, 0, -1, 9223372036854775808]
    ),
    ?assertEqual(0, meck:num_calls(group_member_logic, leave, 3)),
    {ok, #{status := 200}, _} = group_member_handler:init(Kick, State),
    {ok, #{status := 503}, _} = group_member_handler:init(request([71, 72]), State),
    ?assertEqual(1, meck:num_calls(group_member_logic, leave, 3)),
    ?assertEqual(1, meck:num_calls(msg_journal_c2g_leave, route, 4)),
    ?assertEqual(3, meck:num_calls(msg_journal_ws_session, authorize_http, 1)).

request(Uids) ->
    #{
        method => <<"POST">>,
        path => <<"/api/v1/group_member/leave">>,
        headers => #{<<"authorization">> => <<"fixture">>, <<"did">> => <<"did-71">>},
        params => #{<<"gid">> => <<"42">>, <<"member_uids">> => Uids}
    }.

authorize(Req) ->
    auth_middleware_api_v1:execute(Req, #{handler_opts => #{action => leave}}).

mocks() ->
    Identity = #{current_uid => 71, auth_did => <<"did-71">>},
    [
        {config_ds, [{env, 2, fun(api_auth_switch, _) -> <<"off">> end}]},
        {imboy_router, [{open, 0, fun() -> [] end}, {option, 0, fun() -> [] end}]},
        {auth_ds, [
            {remove_last_forward_slash, 1, fun(Path) -> Path end},
            {verify_sign, 2, fun
                (#{unsigned := true} = R, _) -> {stop, R#{status => 902}};
                (R, E) -> {ok, R, E}
            end},
            {native_journal_identity, 1, fun
                (<<"fixture">>) -> {ok, Identity};
                (<<"revoked">>) -> {ok, Identity#{revoked => true}}
            end},
            {condition, 5, fun(false, false, <<"fixture">>, R, E) ->
                {ok, R, E#{handler_opts := #{current_uid => 71, current_did => <<"did-71">>, action => leave}}}
            end},
            {current_uid, 1, fun(#{current_uid := Uid}) -> Uid end}
        ]},
        {msg_journal_ws_session, [
            {authorize_http, 1, fun
                (#{revoked := true}) -> {error, unavailable};
                (I) -> {ok, I}
            end}
        ]},
        {elib_param, [{post, 1, fun(#{params := Body}) -> Body end}]},
        {imboy_rate_limit, [{check, 2, fun(three_second_once, {group_member, 71}) -> ok end}]},
        {msg_journal_c2g_leave, [
            {route, 4, fun(42, 71, <<"fixture">>, #{journal_http_auth := Auth}) when
                Auth =:= Identity
            ->
                ok
            end}
        ]},
        {group_member_logic, [
            {journal_group_epoch, 1, fun(42) -> unowned end},
            {leave, 3, fun(72, 42, 71) -> ok end}
        ]},
        {elib_response, [
            {success, 2, fun(R, Body) -> R#{status => 200, payload => Body} end},
            {success, 3, fun(R, _, _) -> R#{status => 200} end},
            {error_with_status, 4, fun(R, Status, _, _) -> R#{status => Status} end}
        ]}
    ].
