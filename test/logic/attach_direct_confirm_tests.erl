-module(attach_direct_confirm_tests).
-include_lib("eunit/include/eunit.hrl").

confirm_test_() ->
    Success = [
        {"group guard and binary time", fun() -> confirm_success(<<"group">>) end},
        {"channel guard and binary time", fun() -> confirm_success(<<"channel">>) end},
        {"private null ref and binary time", fun confirm_private/0},
        {"unknown reason formatting", fun reason_format/0},
        {"unknown is not reported when ledger write fails", fun unknown_write_fails/0},
        {"rejected is not reported when outcome write fails", fun rejected_write_fails/0},
        {"rejected is not reported when final transition loses", fun rejected_transition_loses/0}
    ],
    Missing = [
        {lists:flatten(io_lib:format("~s missing ref ~p", [Scope, Ref])), fun() ->
            confirm_missing_ref(Scope, Ref)
        end}
     || Scope <- [<<"group">>, <<"channel">>], Ref <- [undefined, null, <<>>]
    ],
    Denied = [
        {lists:flatten(io_lib:format("~s guard rejects ~p", [Scope, Denial])), fun() ->
            confirm_denied(Scope, Denial)
        end}
     || Scope <- [<<"group">>, <<"channel">>], Denial <- [nonmember, archived]
    ],
    Cases = Success ++ Missing ++ Denied ++ [
        {"background projector probe stays inside the mock face", fun
            projector_probe_covered/0
        }
    ],
    %% A global meck in the full application VM can intercept real Journal
    %% activation/projector queries. Keep each original named case and its
    %% setup/cleanup inside a fresh peer without the application supervisors.
    [{Name, pure_mock_fixture:isolated(fun() -> run_isolated_case(TestFun) end)}
     || {Name, TestFun} <- Cases].

run_isolated_case(TestFun) ->
    false = lists:keymember(imboy, 1, application:which_applications()),
    undefined = whereis(group_journal_activation),
    undefined = whereis(msg_journal_projector),
    State = setup(),
    try
        TestFun()
    after
        cleanup(State)
    end.

mock_modules() ->
    [
        elib_pg,
        attach_direct_attempt_repo,
        attachment_storage_garage,
        attachment_repo,
        workspace_resolver,
        attachment_storage,
        attachment_worker_port,
        attachment_ds
    ].

setup() ->
    [meck:new(Module, [no_link]) || Module <- lists:droplast(mock_modules())],
    meck:new(attachment_ds, [no_link, passthrough]),
    %% full199 夹具隔离：全量 VM 中先行套件 boot 的 imboy_app 会留下常驻
    %% msg_journal_projector（imboy_sup permanent 子进程，VM 单例），其轮询探针
    %% （msg_journal_c2c_projector_callback:check_legacy_prefix/3 → elib_pg:query/2，
    %% 形状 fn_msg_journal_owner_status）会在本套件的 mock 窗口调入；full198 六例
    %% MECK_INVALID(elib_pg) 的实证调用形状（suite.log:39886 history）。按该形状
    %% 补 UNREGISTERED+追平桩使 projector 判空闲（check_legacy_prefix 首子句 ok）；
    %% fixture/2 随后覆盖为含夹具子句的完整 mock 面（同形状子句语义一致）。
    %% 断言面不变，只把环境噪声纳入 mock 契约。
    meck:expect(elib_pg, query, fun
        (<<"SELECT phase, committed_p, generation, lease_valid FROM public.fn_msg_journal_owner_status", _/binary>>, [
            _Consumer, _Partition
        ]) ->
            {ok, [
                #{
                    <<"phase">> => <<"UNREGISTERED">>,
                    <<"committed_p">> => 1 bsl 62,
                    <<"generation">> => 0,
                    <<"lease_valid">> => false
                }
            ]}
    end),
    %% finalize 自 e9e77aca7 起新增 verify_candidate_content：
    %% frozen_location → verify_location。fixture 的 ns/摘要是假值，无法解析真实
    %% 冻结身份；本套件以 head_bounded 模拟 copy 成功，字节校验负向行为由
    %% W403/W601 套件覆盖，此处补 ok 桩对齐新契约（确认/守卫断言不变）。容错并发 meck。
    ASStarted =
        try
            ok = meck:new(attachment_storage, [passthrough, no_link]),
            true
        catch
            error:{already_started, _} -> false
        end,
    ok = meck:expect(attachment_storage, frozen_location, fun(_Key, _Row) ->
        {ok, #{driver => garage, namespace => <<"fixture-ns">>, container => <<"fixture-bucket">>}}
    end),
    WPStarted =
        try
            ok = meck:new(attachment_worker_port, [passthrough, no_link]),
            true
        catch
            error:{already_started, _} -> false
        end,
    ok = meck:expect(attachment_worker_port, verify_location, fun(_Loc, _Sha, _Size) -> ok end),
    {ASStarted, WPStarted}.

cleanup({ASStarted, WPStarted}) ->
    [meck:unload(Module) || Module <- lists:reverse(mock_modules())],
    case WPStarted of
        true -> meck:unload(attachment_worker_port);
        false -> ok
    end,
    case ASStarted of
        true -> meck:unload(attachment_storage);
        false -> ok
    end.

fixture(Scope, Ref) ->
    Row = #{
        <<"direct_state">> => <<"FINALIZING">>,
        <<"direct_expected">> => #{<<"size_bytes">> => 10, <<"sha256">> => sha()},
        <<"creator_user_id">> => 123,
        <<"scope">> => Scope,
        <<"upload_registration">> => #{<<"declaration">> => #{<<"scope_ref">> => Ref}},
        <<"storage_driver">> => <<"garage">>,
        <<"storage_namespace">> => <<"fixture-ns">>,
        <<"storage_container">> => <<"fixture-bucket">>,
        <<"storage_locator_sha256">> => <<"fixture-locator">>
    },
    Attempt = #{
        <<"attempt_state">> => <<"CREATED">>,
        <<"attempt_no">> => 1,
        <<"source_key">> => <<"fixture-source">>,
        <<"target_key">> => target_key(),
        <<"target_namespace">> => <<"fixture-ns">>,
        <<"target_container">> => <<"fixture-bucket">>
    },
    meck:expect(elib_pg, query, fun
        (<<"SELECT phase, committed_p, generation, lease_valid FROM public.fn_msg_journal_owner_status", _/binary>>, [
            _Consumer, _Partition
        ]) ->
            %% 同 setup/0：projector 轮询探针按空闲形状应答（覆盖含夹具子句的窗口）。
            {ok, [
                #{
                    <<"phase">> => <<"UNREGISTERED">>,
                    <<"committed_p">> => 1 bsl 62,
                    <<"generation">> => 0,
                    <<"lease_valid">> => false
                }
            ]};
        (_Sql, [ObjectKey]) ->
            ?assertEqual(object_key(), ObjectKey),
            {ok, [Row]}
    end),
    meck:expect(elib_pg, with_physical_guard_retry_tx, fun(Transaction) ->
        try
            Transaction(self())
        catch
            throw:{abort_tx, Reason} -> {error, Reason}
        end
    end),
    meck:expect(
        attach_direct_attempt_repo,
        get_tx,
        fun(_Conn, _Key, 1) -> {ok, Attempt} end
    ),
    meck:expect(
        attach_direct_attempt_repo,
        mark_dispatched_tx,
        fun(_Conn, _Key, 1) -> ok end
    ),
    meck:expect(
        attach_direct_attempt_repo,
        record_outcome_tx,
        fun(_Conn, _Key, 1, copy_completed, undefined) -> ok end
    ),
    meck:expect(
        attach_direct_attempt_repo,
        record_proof_tx,
        fun(_Conn, _Key, 1, _Sha, 10) -> ok end
    ),
    meck:expect(
        attachment_storage_garage,
        copy_dispatch,
        fun(_Ns, _Container, _Source, _Target) -> {ok, #{}} end
    ),
    meck:expect(
        attachment_storage_garage,
        head_bounded,
        fun(_Ns, _Container, _Target) -> {ok, #{size => 10}} end
    ),
    %% verify_candidate_content（src/logic/attach_direct_logic.erl:731）在
    %% settle_outcome 的 copy_ok 路径解析 frozen_location 并经 worker 校验
    %% candidate 字节；fixture 没有真实 registry/worker，桩成 garage + ok
    %% 使拷贝成功路径能走到 confirm_winner（记录 copy_completed）。
    meck:expect(
        attachment_storage,
        frozen_location,
        fun(_ObjectKey, _Row) ->
            {ok, #{
                driver => garage,
                garage_config => #{},
                container => <<"fixture-bucket">>,
                key => target_key()
            }}
        end
    ),
    meck:expect(
        attachment_worker_port,
        verify_location,
        fun(_Candidate, _Sha, _Size) -> ok end
    ).

guard_fixture(Status, Member) ->
    meck:expect(
        attachment_repo,
        lock_upload_organization_tx,
        fun(_Conn, _Target, 123) -> ok end
    ),
    meck:expect(workspace_resolver, resolve_workspace_tx, fun(Conn, _Target) ->
        ?assertEqual(self(), Conn),
        {ok, 77}
    end),
    meck:expect(elib_pg, query, fun(Conn, Sql, [77]) ->
        ?assertEqual(self(), Conn),
        ?assertEqual(<<"SELECT status FROM workspace WHERE id = $1 FOR UPDATE">>, Sql),
        {ok, [#{<<"status">> => Status}]}
    end),
    meck:expect(
        attachment_repo,
        authorize_upload_scope_tx_retryable,
        fun(_Conn, _Kind, 42, 123) -> Member end
    ).

save_fixture(Scope, ExpectedRef) ->
    meck:expect(attachment_ds, save_confirmed_tx, fun(Conn, CreatedAt, 123, [Attach]) ->
        ?assertEqual(self(), Conn),
        ?assert(is_binary(CreatedAt)),
        ?assert(is_integer(calendar:rfc3339_to_system_time(binary_to_list(CreatedAt)))),
        ?assertEqual(Scope, maps:get(<<"scope">>, Attach)),
        ?assertEqual(ExpectedRef, maps:get(<<"scope_ref">>, Attach)),
        ?assertEqual(target_key(), maps:get(<<"storage_physical_key">>, Attach)),
        ?assertEqual(sha(), maps:get(<<"file_hash256">>, Attach)),
        case Scope of
            <<"group">> ->
                assert_guard_called(group);
            <<"channel">> ->
                assert_guard_called(channel);
            <<"private">> ->
                ?assertEqual(
                    0,
                    meck:num_calls(
                        attachment_ds, ensure_upload_scope_tx_retryable, '_'
                    )
                )
        end,
        ok
    end),
    meck:expect(
        attach_direct_attempt_repo,
        winner_pin_tx,
        fun(Conn, Key, 1, Target, Sha) ->
            ?assertEqual({self(), object_key(), target_key(), sha()}, {Conn, Key, Target, Sha}),
            ?assertEqual(1, meck:num_calls(attachment_ds, save_confirmed_tx, '_')),
            ok
        end
    ),
    %% #326：落定同事务的暂存回收调用在 confirm 链上必须发生。
    meck:expect(
        attach_direct_attempt_repo,
        winner_staging_reclaim_tx,
        fun(Conn, Key) ->
            ?assertEqual(self(), Conn),
            ?assertEqual(1, meck:num_calls(attach_direct_attempt_repo, winner_pin_tx, '_')),
            ok
        end
    ).

assert_guard_called(Kind) ->
    ?assertEqual(
        1,
        meck:num_calls(
            attachment_ds,
            ensure_upload_scope_tx_retryable,
            [self(), {Kind, <<"42">>}, 123]
        )
    ),
    ?assertEqual(
        1,
        meck:num_calls(
            attachment_repo,
            lock_upload_organization_tx,
            [self(), {Kind, 42}, 123]
        )
    ),
    ?assertEqual(1, meck:num_calls(workspace_resolver, resolve_workspace_tx, [self(), {Kind, 42}])),
    ?assertEqual(
        1,
        meck:num_calls(
            attachment_repo,
            authorize_upload_scope_tx_retryable,
            [self(), Kind, 42, 123]
        )
    ).

confirm_success(Scope) ->
    fixture(Scope, <<"42">>),
    guard_fixture(<<"active">>, true),
    save_fixture(Scope, <<"42">>),
    assert_confirmed().

confirm_private() ->
    fixture(<<"private">>, null),
    save_fixture(<<"private">>, null),
    assert_confirmed().

assert_confirmed() ->
    ?assertEqual(
        {ok, #{
            state => <<"CONFIRMED">>,
            attempt_id => 1,
            object_key => object_key(),
            size => 10
        }},
        attach_direct_logic:finalize(object_key(), 1)
    ),
    ?assertEqual(1, meck:num_calls(attach_direct_attempt_repo, winner_pin_tx, '_')),
    assert_mocks_valid().

confirm_missing_ref(Scope, Ref) ->
    fixture(Scope, Ref),
    ?assertEqual({error, missing_scope_ref}, attach_direct_logic:finalize(object_key(), 1)),
    ?assertEqual(0, meck:num_calls(attachment_ds, ensure_upload_scope_tx_retryable, '_')),
    ?assertEqual(0, meck:num_calls(attachment_repo, lock_upload_organization_tx, '_')),
    assert_no_confirmation().

confirm_denied(Scope, Denial) ->
    fixture(Scope, <<"42">>),
    Expected =
        case Denial of
            nonmember ->
                guard_fixture(<<"active">>, false),
                {error, forbidden};
            archived ->
                guard_fixture(<<"archived">>, true),
                workspace_guard:archived_error()
        end,
    ?assertEqual(Expected, attach_direct_logic:finalize(object_key(), 1)),
    ?assertEqual(1, meck:num_calls(attachment_repo, lock_upload_organization_tx, '_')),
    ExpectedAuthCalls =
        case Denial of
            nonmember -> 1;
            archived -> 0
        end,
    ?assertEqual(
        ExpectedAuthCalls,
        meck:num_calls(
            attachment_repo, authorize_upload_scope_tx_retryable, '_'
        )
    ),
    assert_no_confirmation().

assert_no_confirmation() ->
    ?assertEqual(0, meck:num_calls(attachment_ds, save_confirmed_tx, '_')),
    ?assertEqual(0, meck:num_calls(attach_direct_attempt_repo, winner_pin_tx, '_')),
    assert_mocks_valid().

reason_format() ->
    ?assertEqual(<<"{unexpected,42}">>, attach_direct_logic:reason_bin({unexpected, 42})),
    ?assertEqual(<<"copy_timeout">>, attach_direct_logic:reason_bin(copy_timeout)),
    ?assertEqual(<<"storage_status_503">>, attach_direct_logic:reason_bin({storage_status, 503})),
    ?assertEqual(<<"fixture">>, attach_direct_logic:reason_bin(<<"fixture">>)),
    assert_mocks_valid().

unknown_write_fails() ->
    fixture(<<"private">>, null),
    meck:expect(attachment_storage_garage, copy_dispatch, fun(_, _, _, _) -> {error, timeout} end),
    meck:expect(attach_direct_attempt_repo, record_outcome_tx, fun(_, _, 1, unknown_quarantined, _) ->
        {error, synthetic_ledger_failure}
    end),
    ?assertEqual(
        {error, {outcome_unconfirmed, {error, synthetic_ledger_failure}}},
        attach_direct_logic:finalize(object_key(), 1)
    ),
    ?assertEqual(1, meck:num_calls(attachment_storage_garage, copy_dispatch, '_')),
    ?assertEqual(0, meck:num_calls(attach_direct_attempt_repo, winner_pin_tx, '_')),
    assert_mocks_valid().

rejected_write_fails() ->
    fixture(<<"private">>, null),
    meck:expect(attachment_storage_garage, copy_dispatch, fun(_, _, _, _) ->
        {error, copy_xml_error}
    end),
    meck:expect(attach_direct_attempt_repo, record_outcome_tx, fun(_, _, 1, copy_completed, _) ->
        {error, synthetic_ledger_failure}
    end),
    ?assertEqual(
        {error, {outcome_unconfirmed, {error, synthetic_ledger_failure}}},
        attach_direct_logic:finalize(object_key(), 1)
    ),
    ?assertEqual(1, meck:num_calls(attachment_storage_garage, copy_dispatch, '_')),
    ?assertEqual(0, meck:num_calls(attach_direct_attempt_repo, transition_tx, '_')),
    assert_mocks_valid().

rejected_transition_loses() ->
    fixture(<<"private">>, null),
    meck:expect(attachment_storage_garage, copy_dispatch, fun(_, _, _, _) ->
        {error, copy_xml_error}
    end),
    meck:expect(attach_direct_attempt_repo, record_outcome_tx, fun(_, _, 1, copy_completed, _) ->
        ok
    end),
    meck:expect(attach_direct_attempt_repo, transition_tx, fun(_, _, _, _, _, _) ->
        {error, cas_lost}
    end),
    ?assertEqual({error, cas_lost}, attach_direct_logic:finalize(object_key(), 1)),
    ?assertEqual(1, meck:num_calls(attachment_storage_garage, copy_dispatch, '_')),
    assert_mocks_valid().

assert_mocks_valid() ->
    %% validate=false = mock 收到未被 expect 的调用（跨套件顺序耦合的
    %% 典型症状：前序套件残留进程在用例期间调入 mock）。失败时打印
    %% history 定位意外调用者——诊断增量，断言语义不变。
    [
        case meck:validate(Module) of
            true ->
                ok;
            false ->
                io:format(
                    user,
                    "MECK_INVALID module=~p history=~0p~n",
                    [Module, meck:history(Module)]
                ),
                ?assert(meck:validate(Module))
        end
     || Module <- mock_modules()
    ].

%% full199 回归钉：常驻 msg_journal_projector 的轮询探针形状必须落在 mock 面内
%% （full198 六例 MECK_INVALID(elib_pg) 同根因）。探针若未被覆盖，elib_pg:query/2
%% 即 function_clause，本用例红——防止 mock 面回退；只钉夹具契约，不改产品断言。
projector_probe_covered() ->
    Sql =
        <<"SELECT phase, committed_p, generation, lease_valid FROM public.fn_msg_journal_owner_status($1::text,$2::text)">>,
    {ok, [
        #{
            <<"phase">> := <<"UNREGISTERED">>,
            <<"committed_p">> := P,
            <<"generation">> := 0,
            <<"lease_valid">> := false
        }
    ]} = elib_pg:query(Sql, [<<"postgres-projector-v1">>, <<"c2c:probe:probe">>]),
    ?assert(is_integer(P) andalso P >= 0),
    assert_mocks_valid().

object_key() -> <<"direct-fixture.bin">>.
target_key() -> <<"direct-c/fixture">>.
sha() -> binary:copy(<<"a">>, 64).
