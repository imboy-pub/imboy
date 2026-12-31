-module(msg_journal_release_lifecycle_tests).
-include_lib("eunit/include/eunit.hrl").

validate_accepts_config_without_engine_key_test() ->
    application:unset_env(imboy_journal, storage_engine),
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, "/private/tmp/imboy_journal_test_validate"),
    ?assertEqual(ok, imboy_journal_boot:validate_journal_runtime_config()),
    application:unset_env(imboy_journal, mode),
    application:unset_env(imboy_journal, data_dir).

validate_rejects_relative_data_dir_test() ->
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, "data/relative_journal"),
    ?assertError(
        {invalid_config, journal_data_dir_must_be_absolute, _},
        imboy_journal_boot:validate_journal_runtime_config()
    ),
    application:unset_env(imboy_journal, mode),
    application:unset_env(imboy_journal, data_dir).

validate_rejects_unknown_mode_test() ->
    ok = application:set_env(imboy_journal, mode, neither),
    ?assertError(
        {invalid_config, journal_mode, neither},
        imboy_journal_boot:validate_journal_runtime_config()
    ),
    application:unset_env(imboy_journal, mode).

projector_specs_always_include_journal_test() ->
    %% 契约：journal projector 恒挂（不随 feature 门控消失）。a5f0af282 起
    %% group_parent_authority_recovery 与其在同一非门控列表恒挂，原先的
    %% 「恰好一个 spec」断言过期——改为包含式断言，两者都锁住。
    Specs = imboy_sup:journal_projector_specs(),
    ?assertMatch([#{id := msg_journal_projector} | _], Specs),
    ?assert(
        lists:any(
            fun(#{id := Id}) -> Id =:= group_parent_authority_recovery end,
            Specs
        )
    ),
    ?assert(lists:any(fun(#{id := Id}) -> Id =:= group_journal_activation end, Specs)).

%% ── 独立 Journal（journal_transport=remote）的启动装配 ──

transport_mode_defaults_to_local_and_ignores_unknown_values_test() ->
    %% 独立 Journal 必须是显式选择：缺省与未知取值都落在嵌入式。
    application:unset_env(imboy, journal_transport),
    ?assertEqual(local, imboy_journal_boot:mode()),
    with_env([{journal_transport, neither}], fun() ->
        ?assertEqual(local, imboy_journal_boot:mode())
    end),
    with_env([{journal_transport, remote}], fun() ->
        ?assertEqual(remote, imboy_journal_boot:mode())
    end).

local_transport_needs_no_endpoint_test() ->
    %% 嵌入式部署不配端点：校验必须通过，缺省配置不受影响。
    application:unset_env(imboy, journal_transport),
    application:unset_env(imboy, journal_transport_remote),
    ?assertEqual(ok, imboy_journal_boot:validate_transport_config()).

remote_transport_accepts_complete_endpoint_test() ->
    with_env(
        [{journal_transport, remote}, {journal_transport_remote, transport_endpoint()}],
        fun() -> ?assertEqual(ok, imboy_journal_boot:validate_transport_config()) end
    ).

remote_transport_refuses_missing_endpoint_test() ->
    %% fail-fast：remote 是显式部署选择，端点缺失没有安全的降级去处。
    application:unset_env(imboy, journal_transport_remote),
    with_env(
        [{journal_transport, remote}],
        fun() ->
            ?assertError(
                {invalid_config, journal_transport_remote, undefined},
                imboy_journal_boot:validate_transport_config()
            )
        end
    ).

remote_transport_refuses_partial_endpoint_test() ->
    Endpoint = maps:remove(keyfile, transport_endpoint()),
    with_env(
        [{journal_transport, remote}, {journal_transport_remote, Endpoint}],
        fun() ->
            ?assertError(
                {invalid_config, journal_transport_remote, {missing_keys, [keyfile]}},
                imboy_journal_boot:validate_transport_config()
            )
        end
    ).

remote_mode_rekey_guard_does_not_read_a_local_data_dir_test() ->
    %% remote 下本节点不打开 Journal 数据目录：守卫不得去判定一个它不持有的目录。
    %% 把 data_dir 指到必然不可读的位置——local 口径以 txn_dir_unreadable 拒启，
    %% remote 必须不受影响；后半段同时证明这个探针本身是有效的。
    Prev = application:get_env(imboy_journal, data_dir),
    ok = application:set_env(imboy_journal, data_dir, "/dev/null"),
    try
        with_env([{journal_transport, remote}], fun() ->
            ?assertEqual(ok, imboy_journal_rekey_guard:guard())
        end),
        ?assertError(
            {journal_rekey_txn_guard, {txn_dir_unreadable, _, _}},
            imboy_journal_rekey_guard:guard()
        )
    after
        restore_env(imboy_journal, data_dir, Prev)
    end.

local_mode_start_transport_client_is_a_no_op_test() ->
    %% 嵌入式形态下 child 入口不占 supervision tree 的位置。
    ?assertEqual(ignore, imboy_journal_boot:start_transport_client()).

transport_client_starts_before_the_projector_test() ->
    %% remote 下 projector 一启动就经分流读 Journal：连接进程必须先于它在
    %% supervision tree 里就位。
    {ok, {_, Children}} = imboy_sup:init([]),
    Ids = [Id || #{id := Id} <- Children],
    ?assert(lists:member(msg_journal_transport_client, Ids)),
    ?assert(lists:member(msg_journal_projector, Ids)),
    ?assert(
        position_of(msg_journal_transport_client, Ids) <
            position_of(msg_journal_projector, Ids)
    ).

transport_endpoint() ->
    #{
        host => "127.0.0.1",
        port => 19443,
        server_name => "journal.example.test",
        cacertfile => "/tmp/uirv1-test/ca.pem",
        certfile => "/tmp/uirv1-test/client.pem",
        keyfile => "/tmp/uirv1-test/client.key"
    }.

with_env(Pairs, Fun) ->
    lists:foreach(fun({K, V}) -> ok = application:set_env(imboy, K, V) end, Pairs),
    try
        Fun()
    after
        lists:foreach(fun({K, _}) -> application:unset_env(imboy, K) end, Pairs)
    end.

restore_env(App, Key, {ok, Value}) -> application:set_env(App, Key, Value);
restore_env(App, Key, undefined) -> application:unset_env(App, Key).

position_of(Id, Ids) -> length(lists:takewhile(fun(E) -> E =/= Id end, Ids)).

managed_projection_lane_test() ->
    Prior = application:get_env(imboy_journal, projection_authority),
    try
        application:unset_env(imboy_journal, projection_authority),
        HasLane = fun() ->
            lists:any(
                fun(#{id := Id}) -> Id =:= msg_journal_owned_lane end,
                imboy_sup:journal_projector_specs()
            )
        end,
        ?assertNot(HasLane()),
        application:set_env(
            imboy_journal, projection_authority, {{<<"d">>, <<"t">>, <<"l">>}, <<0:256>>}
        ),
        ?assert(HasLane()),
        ?assertMatch(
            [
                #{id := msg_journal_projector},
                #{
                    id := msg_journal_grant_coordinator,
                    start := {msg_journal_grant_coordinator, start_link, []}
                },
                #{id := msg_journal_owned_lane}
                | _
            ],
            imboy_sup:journal_projector_specs()
        ),
        with_env(
            [
                {projection_controller, missing_projection_controller},
                {projection_grant_provider, msg_journal_grant_coordinator}
            ],
            fun() ->
                ?assertEqual(
                    {stop, projection_bootstrap_unconfirmed},
                    msg_journal_grant_coordinator:init(bootstrap)
                )
            end
        )
    after
        case Prior of
            undefined -> application:unset_env(imboy_journal, projection_authority);
            {ok, Value} -> application:set_env(imboy_journal, projection_authority, Value)
        end
    end.
