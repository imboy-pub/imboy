-module(attach_logic_tests).
%%%
% attach_logic 单元测试（资源访问控制版）
% 覆盖：
%   presign/5  类型白名单 + can_upload 上传权（public/private/c2c/group + channel/moment 占位）
%   confirm/5  越权守卫(skip head) + HEAD 真实性核实 + scope 落库
%   view_url/2 authorize/2 六分支全覆盖（public/private/c2c/group/channel/moment）+ fail-closed
%%%

-include_lib("eunit/include/eunit.hrl").
-include_lib("eunit_setup.hrl").

%% 与 elib_oss:?MAX_FILE_SIZE 保持一致（100MB）
-define(MAX_SIZE, 100 * 1024 * 1024).

set_garage_env() ->
    application:set_env(imboy, garage, #{
        endpoint => <<"http://127.0.0.1:3900">>,
        bucket => <<"imboy">>,
        public_bucket => <<"imboy-public">>,
        public_base_url => <<"https://s3.imboy.pub">>,
        access_key => <<"GKtest">>,
        secret_key => <<"testsecret">>
    }).

with_garage_env(Fun) ->
    Prior = application:get_env(imboy, garage),
    try
        set_garage_env(),
        Fun()
    after
        case Prior of
            {ok, Value} -> application:set_env(imboy, garage, Value);
            undefined -> application:unset_env(imboy, garage)
        end
    end.

%% Preserve the repository contract without another lookup, retry or exception map.
%% 逻辑边界不增加查找、重试或异常转换，精确传递原始 receipt 和冻结身份。
recheck_content_pin_delegates_unchanged_test() ->
    Key = <<"u9/file/frozen.txt">>,
    Receipt = #{
        <<"version">> => 1,
        <<"sha256">> => binary:copy(<<"a">>, 64),
        <<"size_bytes">> => <<"7">>,
        <<"mime">> => <<"text/plain">>
    },
    Identity = #{
        driver => disk,
        namespace => <<"frozen-ns">>,
        container => <<"bucket">>,
        key => Key,
        locator_digest => binary:copy(<<"b">>, 64)
    },
    ok = meck:new(attach_pending_repo, [no_link]),
    try
        lists:foreach(
            fun(Result) ->
                meck:expect(attach_pending_repo, recheck_content_pin, fun(K, R, I) ->
                    ?assertEqual({Key, Receipt, Identity}, {K, R, I}),
                    Result
                end),
                Before = meck:num_calls(attach_pending_repo, recheck_content_pin, '_'),
                ?assertEqual(Result, attach_logic:recheck_content_pin(Key, Receipt, Identity)),
                ?assertEqual(
                    Before + 1, meck:num_calls(attach_pending_repo, recheck_content_pin, '_')
                )
            end,
            [
                ok,
                {error, content_mismatch},
                {error, session_not_renewable},
                {error, tombstone},
                {error, location_changed},
                {error, not_found},
                {error, {database, closed}}
            ]
        ),
        meck:expect(attach_pending_repo, recheck_content_pin, fun(_, _, _) ->
            erlang:error(recheck_failed)
        end),
        ?assertException(
            error,
            recheck_failed,
            attach_logic:recheck_content_pin(Key, Receipt, Identity)
        )
    after
        meck:unload(attach_pending_repo)
    end.

%% ===================================================================
%% presign：MIME 白名单 + can_upload 上传权
%% ===================================================================

presign_rejects_invalid_mime_test() ->
    ?assertEqual(
        {error, invalid_file_type},
        attach_logic:presign(
            1, <<"a.exe">>, <<"application/x-msdownload">>, <<"private">>, undefined
        )
    ).

presign_private_ok_returns_bound_key_test_() ->
    ?WITH_MECKS(
        [
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun presign_private_ok_body/0
    ).

presign_private_ok_body() ->
    with_garage_env(fun() ->
        {ok, Data} = attach_logic:presign(
            789, <<"a.png">>, <<"image/png">>, <<"private">>, undefined
        ),
        ?assertMatch(<<"u789/file/", _/binary>>, maps:get(<<"object_key">>, Data)),
        ?assert(is_binary(maps:get(<<"put_url">>, Data))),
        ?assert(is_integer(maps:get(<<"expires_at">>, Data))),
        %% 非 public 不返回 public_url
        ?assertEqual(error, maps:find(<<"public_url">>, Data))
    end).

presign_arbitrary_file_as_binary_test_() ->
    ?WITH_MECKS(
        [
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun presign_arbitrary_body/0
    ).

presign_arbitrary_body() ->
    with_garage_env(fun() ->
        lists:foreach(
            fun(Name) ->
                {ok, Data} = attach_logic:presign(
                    789, Name, <<"application/octet-stream">>, <<"private">>, undefined
                ),
                ?assertMatch(<<"u789/file/", _/binary>>, maps:get(<<"object_key">>, Data)),
                ?assert(is_binary(maps:get(<<"put_url">>, Data)))
            end,
            [<<"settings.toml">>, <<"archive.unknown">>, <<"tool.exe">>]
        )
    end).

presign_public_returns_public_url_test_() ->
    ?WITH_MECKS(
        [
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun presign_public_body/0
    ).

presign_public_body() ->
    with_garage_env(fun() ->
        {ok, Data} = attach_logic:presign(
            52278, <<"head.jpg">>, <<"image/jpeg">>, <<"public">>, undefined
        ),
        ?assertMatch(<<"u52278/avatar/", _/binary>>, maps:get(<<"object_key">>, Data)),
        ?assertMatch(
            <<"https://s3.imboy.pub/u52278/avatar/", _/binary>>, maps:get(<<"public_url">>, Data)
        )
    end).

presign_c2c_member_ok_test_() ->
    ?WITH_MECKS(
        [
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun presign_c2c_body/0
    ).

presign_c2c_body() ->
    with_garage_env(fun() ->
        {ok, Data} = attach_logic:presign(
            1, <<"a.png">>, <<"image/png">>, <<"c2c">>, <<"c2c:1:2">>
        ),
        ?assertMatch(<<"u1/c2c/", _/binary>>, maps:get(<<"object_key">>, Data))
    end).

presign_c2c_non_member_forbidden_test() ->
    with_garage_env(fun() ->
        ?assertEqual(
            {error, forbidden},
            attach_logic:presign(3, <<"a.png">>, <<"image/png">>, <<"c2c">>, <<"c2c:1:2">>)
        )
    end).

presign_group_member_ok_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [{'is_member', 2, fun(66, 1) -> true end}]},
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun() ->
            with_garage_env(fun() ->
                {ok, Data} = attach_logic:presign(
                    1, <<"a.png">>, <<"image/png">>, <<"group">>, <<"66">>
                ),
                ?assertMatch(<<"u1/g66/", _/binary>>, maps:get(<<"object_key">>, Data))
            end)
        end
    ).

presign_group_non_member_forbidden_test_() ->
    ?WITH_MECK(
        group_member_ds,
        [{'is_member', 2, fun(_, _) -> false end}],
        fun() ->
            with_garage_env(fun() ->
                ?assertEqual(
                    {error, forbidden},
                    attach_logic:presign(1, <<"a.png">>, <<"image/png">>, <<"group">>, <<"66">>)
                )
            end)
        end
    ).

presign_channel_subscriber_ok_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [{'authorize_channel_scope', 2, fun(_, _) -> true end}]},
            %% 非频道管理角色（get_role → 0），走订阅判定
            {channel_admin_ds, [{'get_role', 2, fun(_, _) -> 0 end}]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) -> #{<<"access_type">> => 0} end}
            ]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(9, 1) -> true end}]},
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun() ->
            with_garage_env(fun() ->
                {ok, Data} = attach_logic:presign(
                    1, <<"a.png">>, <<"image/png">>, <<"channel">>, <<"9">>
                ),
                ?assertMatch(<<"u1/channel/", _/binary>>, maps:get(<<"object_key">>, Data))
            end)
        end
    ).

presign_channel_non_subscriber_forbidden_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [{'authorize_channel_scope', 2, fun(_, _) -> true end}]},
            {channel_admin_ds, [{'get_role', 2, fun(_, _) -> 0 end}]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) -> #{<<"access_type">> => 0} end}
            ]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(_, _) -> false end}]}
        ],
        fun() ->
            with_garage_env(fun() ->
                ?assertEqual(
                    {error, forbidden},
                    attach_logic:presign(1, <<"a.png">>, <<"image/png">>, <<"channel">>, <<"9">>)
                )
            end)
        end
    ).

presign_paid_channel_subscription_without_purchase_forbidden_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [{'authorize_channel_scope', 2, fun(_, _) -> true end}]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) ->
                    #{
                        <<"id">> => 9,
                        <<"access_type">> => 1,
                        <<"visibility">> => 0,
                        <<"status">> => 1
                    }
                end}
            ]},
            {channel_admin_ds, [{'get_role', 2, fun(9, 1) -> 0 end}]},
            {channel_order_ds, [{'has_purchased', 2, fun(9, 1) -> false end}]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(9, 1) -> true end}]},
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun() ->
            with_garage_env(fun() ->
                ?assertEqual(
                    {error, forbidden},
                    attach_logic:presign(1, <<"a.png">>, <<"image/png">>, <<"channel">>, <<"9">>)
                ),
                ?assertEqual(0, meck:num_calls(channel_subscription_ds, is_subscribed, 2))
            end)
        end
    ).

%% moment 上传设计上放行（scope_ref 发帖时未知，可见性在读时按帖子 ACL 卡）
presign_moment_ok_test_() ->
    ?WITH_MECKS(
        [
            {attach_pending_repo, [
                {register_v5, 6, fun(Key, Bucket, Scope, Uid, ClientId, Registration) ->
                    ?assertMatch(<<"u1/moment/", _/binary>>, Key),
                    ?assertEqual(<<"imboy">>, Bucket),
                    ?assertEqual(<<"moment">>, Scope),
                    ?assertEqual(1, Uid),
                    ?assertEqual(undefined, ClientId),
                    ?assertEqual(
                        #{
                            <<"filename">> => <<"a.png">>,
                            <<"mime">> => <<"image/png">>,
                            <<"scope">> => <<"moment">>,
                            <<"scope_ref">> => null
                        },
                        Registration
                    ),
                    {ok, #{session_state => <<"registered">>, client_upload_id => undefined}}
                end}
            ]}
        ],
        fun() ->
            with_garage_env(fun() ->
                {ok, Data} = attach_logic:presign(
                    1, <<"a.png">>, <<"image/png">>, <<"moment">>, undefined
                ),
                ?assertMatch(<<"u1/moment/", _/binary>>, maps:get(<<"object_key">>, Data)),
                ?assertEqual(1, meck:num_calls(attach_pending_repo, register_v5, 6))
            end)
        end
    ).

%% ===================================================================
%% confirm：越权守卫（上报他人命名空间 key 应被拒，不触达 DB/存储）
%% ===================================================================

confirm_rejects_cross_uid_key_test() ->
    OtherKey = elib_oss:build_object_key(2, <<"private">>, undefined, <<"a.png">>),
    Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
    ?assertEqual(
        {error, forbidden_key},
        attach_logic:confirm(1, OtherKey, <<"private">>, undefined, Meta)
    ).

confirm_rejects_invalid_key_test() ->
    Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
    ?assertEqual(
        {error, invalid_key},
        attach_logic:confirm(1, <<"bad-key">>, <<"private">>, undefined, Meta)
    ).

%% 越权 key 在 HEAD 之前就被拒，绝不触达存储（HEAD）
confirm_cross_uid_skips_head_test_() ->
    ?WITH_MECKS(
        [
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 1, content_type => <<"image/png">>}}
                end}
            ]}
        ],
        fun() ->
            OtherKey = <<"u2/file/20260620/file_x/a.png">>,
            Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
            ?assertEqual(
                {error, forbidden_key},
                attach_logic:confirm(1, OtherKey, <<"private">>, undefined, Meta)
            ),
            ?assertEqual(0, meck:num_calls(elib_oss, head_object, 2))
        end
    ).

%% group 非成员：can_upload 在 HEAD 之前拒绝
confirm_group_non_member_forbidden_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [{'is_member', 2, fun(_, _) -> false end}]},
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 1, content_type => <<"image/png">>}}
                end}
            ]}
        ],
        fun() ->
            Key = <<"u1/g66/20260620/file_x/a.png">>,
            Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
            ?assertEqual(
                {error, forbidden},
                attach_logic:confirm(1, Key, <<"group">>, <<"66">>, Meta)
            ),
            ?assertEqual(0, meck:num_calls(elib_oss, head_object, 2))
        end
    ).

confirm_group_requires_anchor_message_id_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [{'is_member', 2, fun(66, 1) -> true end}]},
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 1, content_type => <<"image/png">>}}
                end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_ds, [{'save', 4, fun(_, _, _, _) -> ok end}]}
        ],
        fun() ->
            Key = <<"u1/g66/20260911/file_x/a.png">>,
            Meta = #{<<"file_hash256">> => <<"abc">>},
            ?assertEqual(
                {error, attachment_anchor_required},
                attach_logic:confirm(1, Key, <<"group">>, <<"66">>, Meta)
            ),
            ?assertEqual(0, meck:num_calls(attachment_ds, save, 4))
        end
    ).

confirm_group_persists_anchor_message_id_test_() ->
    ?WITH_MECKS(
        [
            {group_member_ds, [{'is_member', 2, fun(66, 1) -> true end}]},
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 1, content_type => <<"image/png">>}}
                end}
            ]},
            {workspace_guard, [
                {'abort_on_error', 1, fun(ok) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(F) -> F(fake_conn) end},
                {'with_deadlock_retry_tx', 1, fun(F) -> F(fake_conn) end}
            ]},
            {attachment_ds, [
                {'ensure_upload_scope_tx', 3, fun(fake_conn, {group, <<"66">>}, 1) -> ok end},
                {'ensure_upload_scope_tx_retryable', 3, fun(fake_conn, {group, <<"66">>}, 1) ->
                    ok
                end},
                {'save_confirmed_tx', 4, fun(_, _, _, _) -> ok end},
                {'save_confirmed_tx_retryable', 4, fun(_, _, _, _) -> ok end},
                {'pending_remove', 1, fun(_) -> ok end},
                {'find_by_path', 1, fun(_) -> {error, not_found} end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_repo, [
                {'confirm_if_absent_tx', 4, fun(_Conn, _Now, _Uid, _Attach) -> {ok, 9003, true} end}
            ]}
        ],
        fun() ->
            Key = <<"u1/g66/20260911/file_x/a.png">>,
            Meta = #{
                <<"file_hash256">> => <<"abc">>,
                <<"anchor_msg_id">> => <<"msg-group-attachment-001">>
            },
            ?assertMatch(
                {ok, _},
                attach_logic:confirm(1, Key, <<"group">>, <<"66">>, Meta)
            ),
            [Attach] = meck:capture(
                first, attachment_ds, save_confirmed_tx, ['_', '_', '_', '_'], 4
            ),
            ?assertEqual(
                <<"msg-group-attachment-001">>, maps:get(<<"anchor_msg_id">>, Attach)
            )
        end
    ).

%% ===================================================================
%% confirm：服务端真实性校验（HEAD 核实存在性/真实大小/真实类型）
%% ===================================================================

confirm_rejects_missing_object_test_() ->
    ?WITH_MECKS(
        [
            {elib_oss, [{'head_object', 2, fun(_B, _K) -> {error, not_found} end}]},
            {elib_pg, [
                {'with_tx', 1, fun(F) -> F(fake_conn) end},
                {'with_deadlock_retry_tx', 1, fun(F) -> F(fake_conn) end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_repo, [
                {'confirm_if_absent_tx', 4, fun(_Conn, _Now, _Uid, _Attach) -> {ok, 9001, true} end}
            ]}
        ],
        fun() ->
            Key = <<"u789/file/20260620/file_x/a.png">>,
            Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
            ?assertEqual(
                {error, object_not_found},
                attach_logic:confirm(789, Key, <<"private">>, undefined, Meta)
            ),
            ?assertEqual(0, meck:num_calls(attachment_ds, save, 4))
        end
    ).

confirm_rejects_oversize_object_test_() ->
    ?WITH_MECKS(
        [
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => ?MAX_SIZE + 1, content_type => <<"image/png">>}}
                end},
                {'delete_object', 2, fun(_B, _K) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(F) -> F(fake_conn) end},
                {'with_deadlock_retry_tx', 1, fun(F) -> F(fake_conn) end},
                {'query', 3, fun
                    (fake_conn, [<<"SAVEPOINT ">>, <<"v5_pending_intent_", _/binary>>], []) ->
                        {ok, []};
                    (fake_conn, [<<"RELEASE SAVEPOINT ">>, <<"v5_pending_intent_", _/binary>>], []) ->
                        {ok, []};
                    (
                        fake_conn,
                        <<"SELECT fn_v5_intent_pending_delete($1, $2, $3)">>,
                        [
                            <<"u789/file/20260620/file_x/big.png">>,
                            <<"confirm reject file_too_large">>,
                            <<"reject">>
                        ]
                    ) ->
                        {ok, []}
                end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_ds, [{'save', 4, fun(_, _, _, _) -> ok end}]}
        ],
        fun() ->
            Key = <<"u789/file/20260620/file_x/big.png">>,
            Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
            ?assertEqual(
                {error, file_too_large},
                attach_logic:confirm(789, Key, <<"private">>, undefined, Meta)
            ),
            ?assertEqual(0, meck:num_calls(elib_oss, delete_object, 2)),
            assert_pending_intent_queries(Key),
            ?assertEqual(0, meck:num_calls(attachment_ds, save, 4))
        end
    ).

confirm_rejects_invalid_type_object_test_() ->
    ?WITH_MECKS(
        [
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 1024, content_type => <<"application/x-msdownload">>}}
                end},
                {'delete_object', 2, fun(_B, _K) -> ok end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(F) -> F(fake_conn) end},
                {'with_deadlock_retry_tx', 1, fun(F) -> F(fake_conn) end},
                {'query', 3, fun
                    (fake_conn, [<<"SAVEPOINT ">>, <<"v5_pending_intent_", _/binary>>], []) ->
                        {ok, []};
                    (fake_conn, [<<"RELEASE SAVEPOINT ">>, <<"v5_pending_intent_", _/binary>>], []) ->
                        {ok, []};
                    (
                        fake_conn,
                        <<"SELECT fn_v5_intent_pending_delete($1, $2, $3)">>,
                        [
                            <<"u789/file/20260620/file_x/evil.png">>,
                            <<"confirm reject invalid_file_type">>,
                            <<"reject">>
                        ]
                    ) ->
                        {ok, []}
                end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_ds, [{'save', 4, fun(_, _, _, _) -> ok end}]}
        ],
        fun() ->
            Key = <<"u789/file/20260620/file_x/evil.png">>,
            Meta = #{<<"md5">> => <<"abc">>, <<"mime_type">> => <<"image/png">>, <<"size">> => 10},
            ?assertEqual(
                {error, invalid_file_type},
                attach_logic:confirm(789, Key, <<"private">>, undefined, Meta)
            ),
            ?assertEqual(0, meck:num_calls(elib_oss, delete_object, 2)),
            assert_pending_intent_queries(Key),
            ?assertEqual(0, meck:num_calls(attachment_ds, save, 4))
        end
    ).

assert_pending_intent_queries(Key) ->
    Calls = [
        Args
     || {_, {elib_pg, query, Args}, _} <- meck:history(elib_pg),
        length(Args) =:= 3
    ],
    [
        [fake_conn, [<<"SAVEPOINT ">>, Savepoint], []],
        [
            fake_conn,
            <<"SELECT fn_v5_intent_pending_delete($1, $2, $3)">>,
            [Key, Reason, <<"reject">>]
        ],
        [fake_conn, [<<"RELEASE SAVEPOINT ">>, Savepoint], []]
    ] = Calls,
    ?assertMatch(<<"v5_pending_intent_", _/binary>>, Savepoint),
    ?assertMatch(<<"confirm reject ", _/binary>>, Reason),
    ?assertEqual(3, length(Calls)).

%% 校验通过：用 HEAD 真实 size/mime 落库，且写入 scope/scope_ref
confirm_persists_real_metadata_and_scope_test_() ->
    ?WITH_MECKS(
        [
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 2048, content_type => <<"image/png">>}}
                end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(F) -> F(fake_conn) end},
                {'with_deadlock_retry_tx', 1, fun(F) -> F(fake_conn) end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_repo, [
                {'confirm_if_absent_tx', 4, fun(_Conn, _Now, _Uid, _Attach) -> {ok, 9001, true} end}
            ]}
        ],
        fun() ->
            Key = <<"u789/file/20260620/file_x/a.png">>,
            Meta = #{
                <<"md5">> => <<"deadbeef">>, <<"mime_type">> => <<"text/plain">>, <<"size">> => 10
            },
            ?assertEqual(
                {ok, #{<<"object_key">> => Key}},
                attach_logic:confirm(789, Key, <<"private">>, undefined, Meta)
            ),
            %% 捕获第 4 参（Attach map；前三为 Conn/Now/Uid；first 返回单值）
            AttachMap =
                meck:capture(
                    first,
                    attachment_repo,
                    confirm_if_absent_tx,
                    ['_', '_', '_', '_'],
                    4
                ),
            ?assertEqual(2048, maps:get(<<"size">>, AttachMap)),
            ?assertEqual(<<"image/png">>, maps:get(<<"mime_type">>, AttachMap)),
            ?assertEqual(<<"deadbeef">>, maps:get(<<"file_hash256">>, AttachMap)),
            ?assertEqual(<<"private">>, maps:get(<<"scope">>, AttachMap)),
            ?assertEqual(null, maps:get(<<"scope_ref">>, AttachMap))
        end
    ).

%% public confirm 落库 scope=public 并返回 public_url
confirm_public_returns_public_url_test_() ->
    ?WITH_MECKS(
        [
            {elib_oss, [
                {'head_object', 2, fun(_B, _K) ->
                    {ok, #{size => 100, content_type => <<"image/jpeg">>}}
                end}
            ]},
            {elib_pg, [
                {'with_tx', 1, fun(F) -> F(fake_conn) end},
                {'with_deadlock_retry_tx', 1, fun(F) -> F(fake_conn) end}
            ]},
            {attach_pending_repo, [
                {'status_lookup', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) -> {error, not_found} end}
            ]},
            {attachment_repo, [
                {'confirm_if_absent_tx', 4, fun(_Conn, _Now, _Uid, _Attach) -> {ok, 9002, true} end}
            ]}
        ],
        fun() ->
            with_garage_env(fun() ->
                Key = <<"u52278/avatar/20260620/abc.jpg">>,
                Meta = #{
                    <<"md5">> => <<"x">>, <<"mime_type">> => <<"image/jpeg">>, <<"size">> => 1
                },
                {ok, Data} = attach_logic:confirm(52278, Key, <<"public">>, undefined, Meta),
                ?assertEqual(Key, maps:get(<<"object_key">>, Data)),
                ?assertEqual(
                    <<"https://s3.imboy.pub/", Key/binary>>, maps:get(<<"public_url">>, Data)
                ),
                AttachMap =
                    meck:capture(
                        first,
                        attachment_repo,
                        confirm_if_absent_tx,
                        ['_', '_', '_', '_'],
                        4
                    ),
                ?assertEqual(<<"public">>, maps:get(<<"scope">>, AttachMap))
            end)
        end
    ).

%% ===================================================================
%% view_url + authorize/2 六分支
%% ===================================================================

%% public：直读公开 URL，不签名
authorize_public_direct_url_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"public">>, <<"creator_user_id">> => 2}}
                end}
            ]},
            {elib_oss, [{'public_url_for_key', 1, fun(_K) -> <<"https://pub">> end}]}
        ],
        fun() ->
            %% 任何 uid（含非 owner）都能读
            ?assertEqual({ok, <<"https://pub">>}, attach_logic:view_url(999, <<"u2/avatar/x.jpg">>))
        end
    ).

%% private：owner 放行 / 非 owner 拒绝
authorize_private_owner_grants_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"private">>, <<"creator_user_id">> => 1}}
                end}
            ]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(1, <<"u1/file/a.png">>))
        end
    ).

authorize_private_non_owner_denies_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"private">>, <<"creator_user_id">> => 1}}
                end}
            ]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(2, <<"u1/file/a.png">>)),
            ?assertEqual(0, meck:num_calls(elib_oss, presign_get_for_key, 3))
        end
    ).

%% c2c：会话方放行 / 第三方拒绝（conv_key_vo 真实解析）
authorize_c2c_member_grants_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"id">> => 1, <<"scope">> => <<"c2c">>, <<"scope_ref">> => <<"c2c:1:2">>}}
                end},
                {authorize_c2c_access, 2, fun(2, #{<<"id">> := 1}) -> true end}
            ]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(2, <<"u1/c2c/a.png">>))
        end
    ).

authorize_c2c_third_party_denies_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"c2c">>, <<"scope_ref">> => <<"c2c:1:2">>}}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(3, <<"u1/c2c/a.png">>))
        end
    ).

%% Invalid/missing C2C scope metadata must deny before any membership lookup.
authorize_c2c_invalid_ref_denies_test() ->
    Base = #{<<"scope">> => <<"c2c">>},
    ?assertNot(attach_logic:authorize(2, Base)),
    lists:foreach(
        fun(Ref) ->
            ?assertNot(attach_logic:authorize(2, Base#{<<"scope_ref">> => Ref}))
        end,
        [null, undefined, 42, [<<"c2c:1:2">>], <<>>, <<"invalid">>]
    ),
    ValidRef = Base#{<<"scope_ref">> => <<"c2c:1:2">>},
    ?assertNot(attach_logic:authorize(0, ValidRef)),
    ?assertNot(attach_logic:authorize(-1, ValidRef)).

%% group：同一 statement 校验 active 当前世代与 attachment anchor
authorize_group_member_grants_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{
                        <<"scope">> => <<"group">>,
                        <<"scope_ref">> => <<"66">>,
                        <<"path">> => <<"u1/g66/a.png">>
                    }}
                end},
                {'authorize_group_access', 2, fun(<<"u1/g66/a.png">>, 7) -> true end}
            ]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            %% V3 下载直连（B01 §1/§2）：受限 scope 授权后直签 presigned GET，
            %% 不再签 gateway 票据 URL（attachment_download_ticket:issue 全仓零调用方）。
            ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(7, <<"u1/g66/a.png">>))
        end
    ).

authorize_group_non_member_denies_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{
                        <<"scope">> => <<"group">>,
                        <<"scope_ref">> => <<"66">>,
                        <<"path">> => <<"u1/g66/a.png">>
                    }}
                end},
                {'authorize_group_access', 2, fun(_, _) -> false end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(7, <<"u1/g66/a.png">>))
        end
    ).

%% channel：订阅者放行 / 未订阅拒绝（is_subscribed(ChannelId, Uid) ChannelId 在前）
authorize_channel_subscriber_grants_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'authorize_channel_scope', 2, fun(_, _) -> true end},
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"channel">>, <<"scope_ref">> => <<"9">>}}
                end}
            ]},
            {channel_admin_ds, [{'get_role', 2, fun(_, _) -> 0 end}]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) -> #{<<"access_type">> => 0} end}
            ]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(9, 7) -> true end}]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(7, <<"u1/ch9/a.png">>))
        end
    ).

authorize_channel_non_subscriber_denies_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'authorize_channel_scope', 2, fun(_, _) -> true end},
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"channel">>, <<"scope_ref">> => <<"9">>}}
                end}
            ]},
            {channel_admin_ds, [{'get_role', 2, fun(_, _) -> 0 end}]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) -> #{<<"access_type">> => 0} end}
            ]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(_, _) -> false end}]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(7, <<"u1/ch9/a.png">>))
        end
    ).

%% 付费频道：有效购买放行，即使订阅记录不是访问权来源。
authorize_paid_channel_purchased_grants_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'authorize_channel_scope', 2, fun(_, _) -> true end},
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"channel">>, <<"scope_ref">> => <<"9">>}}
                end}
            ]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) ->
                    #{
                        <<"id">> => 9,
                        <<"access_type">> => 1,
                        <<"visibility">> => 0,
                        <<"status">> => 1
                    }
                end}
            ]},
            {channel_admin_ds, [{'get_role', 2, fun(9, 7) -> 0 end}]},
            {channel_order_ds, [{'has_purchased', 2, fun(9, 7) -> true end}]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(7, <<"u7/ch9/a.png">>))
        end
    ).

%% 付费频道：历史订阅不能替代购买，附件下载必须与正文同样拒绝。
authorize_paid_channel_subscription_without_purchase_denies_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'authorize_channel_scope', 2, fun(_, _) -> true end},
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{<<"scope">> => <<"channel">>, <<"scope_ref">> => <<"9">>}}
                end}
            ]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) ->
                    #{
                        <<"id">> => 9,
                        <<"access_type">> => 1,
                        <<"visibility">> => 0,
                        <<"status">> => 1
                    }
                end}
            ]},
            {channel_admin_ds, [{'get_role', 2, fun(9, 7) -> 0 end}]},
            {channel_order_ds, [{'has_purchased', 2, fun(9, 7) -> false end}]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(9, 7) -> true end}]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(7, <<"u7/ch9/a.png">>)),
            ?assertEqual(0, meck:num_calls(channel_subscription_ds, is_subscribed, 2))
        end
    ).

authorize_paid_channel_purchase_error_mints_no_capability_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {authorize_channel_scope, 2, fun(_, _) -> true end},
                {find_by_path, 1, fun(_) ->
                    {ok, #{<<"scope">> => <<"channel">>, <<"scope_ref">> => <<"9">>}}
                end}
            ]},
            {channel_ds, [
                {find_by_id, 2, fun(_, _) ->
                    #{
                        <<"id">> => 9,
                        <<"access_type">> => 1,
                        <<"visibility">> => 0,
                        <<"status">> => 1
                    }
                end}
            ]},
            {channel_admin_ds, [{get_role, 2, fun(_, _) -> 0 end}]},
            {channel_order_ds, [
                {has_purchased, 2, fun(_, _) ->
                    {error, connection_closed}
                end}
            ]},
            {attachment_download_ticket, [
                {issue, 3, fun(_, _, _) ->
                    error(purchase_error_must_not_issue_ticket)
                end}
            ]},
            {elib_oss, [
                {presign_get_for_key, 3, fun(_, _, _) ->
                    error(purchase_error_must_not_sign_download)
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(7, <<"u7/ch9/a.png">>)),
            ?assertEqual(0, meck:num_calls(attachment_download_ticket, issue, '_')),
            ?assertEqual(0, meck:num_calls(elib_oss, presign_get_for_key, '_'))
        end
    ).

%% 上传者本人：channel scope 下「订阅者可访问」语义优先于 creator 归属，
%% 上传者（creator=查看者）若仍订阅则该频道附件可访问（退订后不可访问，同上例）。
authorize_channel_uploader_subscribed_grants_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'authorize_channel_scope', 2, fun(_, _) -> true end},
                {'find_by_path', 1, fun(_K) ->
                    {ok, #{
                        <<"scope">> => <<"channel">>,
                        <<"scope_ref">> => <<"9">>,
                        <<"creator_user_id">> => 7
                    }}
                end}
            ]},
            {channel_admin_ds, [{'get_role', 2, fun(_, _) -> 0 end}]},
            {channel_ds, [
                {'find_by_id', 2, fun(9, _Fields) -> #{<<"access_type">> => 0} end}
            ]},
            {channel_subscription_ds, [{'is_subscribed', 2, fun(9, 7) -> true end}]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(7, <<"u7/ch9/a.png">>))
        end
    ).

%% V5 前存量频道头像为 scope=private（creator=上传者），v5 身份守卫禁止改
%% scope；读侧兼容：该 path 被活跃频道 avatar 引用时按频道权益放行。
authorize_legacy_private_channel_avatar_subscriber_grants_test() ->
    Modules = [channel_ds, attachment_ds, channel_admin_ds, channel_subscription_ds],
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, Modules),
    try
        meck:expect(channel_ds, find_ids_by_avatar, fun(<<"u3/legacy.jpg">>) -> {ok, [9]} end),
        meck:expect(channel_ds, find_by_id, fun(9, _Fields) -> #{<<"access_type">> => 0} end),
        meck:expect(attachment_ds, authorize_channel_scope, fun(9, 50) -> true end),
        meck:expect(channel_admin_ds, get_role, fun(9, 50) -> 0 end),
        meck:expect(channel_subscription_ds, is_subscribed, fun(9, 50) -> true end),
        Rec = #{
            <<"scope">> => <<"private">>,
            <<"creator_user_id">> => 3,
            <<"path">> => <<"u3/legacy.jpg">>
        },
        ?assert(attach_logic:authorize(50, Rec))
    after
        lists:foreach(fun(M) -> meck:unload(M) end, Modules)
    end.

authorize_legacy_private_channel_avatar_non_subscriber_denies_test() ->
    Modules = [channel_ds, attachment_ds, channel_admin_ds, channel_subscription_ds],
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, Modules),
    try
        meck:expect(channel_ds, find_ids_by_avatar, fun(<<"u3/legacy.jpg">>) -> {ok, [9]} end),
        meck:expect(channel_ds, find_by_id, fun(9, _Fields) -> #{<<"access_type">> => 0} end),
        meck:expect(attachment_ds, authorize_channel_scope, fun(9, 50) -> true end),
        meck:expect(channel_admin_ds, get_role, fun(9, 50) -> 0 end),
        meck:expect(channel_subscription_ds, is_subscribed, fun(9, 50) -> false end),
        Rec = #{
            <<"scope">> => <<"private">>,
            <<"creator_user_id">> => 3,
            <<"path">> => <<"u3/legacy.jpg">>
        },
        ?assertNot(attach_logic:authorize(50, Rec))
    after
        lists:foreach(fun(M) -> meck:unload(M) end, Modules)
    end.

%% 非频道头像引用的 private 附件仍只认 creator，不因查询失败/空结果放行。
authorize_private_non_avatar_lookup_failure_denies_test() ->
    meck:new(channel_ds, [no_link]),
    try
        meck:expect(channel_ds, find_ids_by_avatar, fun(<<"u3/plain.jpg">>) ->
            {error, connection_closed}
        end),
        Rec = #{
            <<"scope">> => <<"private">>,
            <<"creator_user_id">> => 3,
            <<"path">> => <<"u3/plain.jpg">>
        },
        ?assertNot(attach_logic:authorize(50, Rec)),
        ?assert(attach_logic:authorize(3, Rec))
    after
        meck:unload(channel_ds)
    end.

%% moment 用例守卫：moment 族被 preset 物理裁剪（如 agent_hub：ERLC_EXCLUDE
%% 排除 moment 模块且无 IMBOY_FEATURE_MOMENT 宏）时 attach_logic 的
%% authorize_moment_scope 编译为 fail-closed 版，mock 到不了真实 moment 分支
%% ——skip 防假绿（denies 两例在裁剪构建下"碰巧过"即假覆盖）。
moment_ready_() ->
    %% 权威判据 = attach_logic 的 beam 是否含 moment 分支（can_view_post 仅真分支调用）。
    %% 只查 code:which(moment_ds) 不够：make compile 波动可能只补编 moment_ds.beam
    %% 而 attach_logic.beam 仍是 fail-closed 旧态（R8 实测的混合态误放行）。
    case {code:which(moment_ds), code:which(attach_logic)} of
        {M, A} when M =/= non_existing, A =/= non_existing ->
            try beam_lib:chunks(A, [abstract_code]) of
                {ok, {_M2, Ch}} ->
                    {abstract_code, {_V, Forms}} = lists:keyfind(abstract_code, 1, Ch),
                    S = lists:flatten(io_lib:format("~p", [Forms])),
                    string:find(S, "can_view_post") =/= nomatch
            catch
                _:_ -> false
            end;
        _ ->
            false
    end.

moment_guarded_(TestRep) ->
    case moment_ready_() of
        true ->
            TestRep;
        false ->
            [
                {"moment feature trimmed", fun() ->
                    {skip,
                        "attach_logic compiled fail-closed (agent_hub preset): "
                        "moment branch absent from beam"}
                end}
            ]
    end.

%% moment：可见放行 / 不可见拒绝 / post 不存在拒绝
authorize_moment_visible_grants_test_() ->
    moment_guarded_(
        ?WITH_MECKS(
            [
                {attachment_ds, [
                    {'find_by_path', 1, fun(_K) ->
                        {ok, #{<<"scope">> => <<"moment">>, <<"scope_ref">> => <<"555">>}}
                    end}
                ]},
                {moment_ds, [
                    {'get_post', 1, fun(555) -> #{<<"author_uid">> => 1, <<"status">> => 1} end},
                    {'can_view_post', 2, fun(7, _Post) -> true end}
                ]},
                {elib_oss, [
                    {'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}
                ]}
            ],
            fun() ->
                ?assertEqual({ok, <<"https://sig">>}, attach_logic:view_url(7, <<"u1/m555/a.png">>))
            end
        )
    ).

authorize_moment_invisible_denies_test_() ->
    moment_guarded_(
        ?WITH_MECKS(
            [
                {attachment_ds, [
                    {'find_by_path', 1, fun(_K) ->
                        {ok, #{<<"scope">> => <<"moment">>, <<"scope_ref">> => <<"555">>}}
                    end}
                ]},
                {moment_ds, [
                    {'get_post', 1, fun(555) -> #{<<"author_uid">> => 1, <<"status">> => 1} end},
                    {'can_view_post', 2, fun(_, _) -> false end}
                ]}
            ],
            fun() ->
                ?assertEqual({error, forbidden}, attach_logic:view_url(7, <<"u1/m555/a.png">>))
            end
        )
    ).

authorize_moment_missing_post_denies_test_() ->
    moment_guarded_(
        ?WITH_MECKS(
            [
                {attachment_ds, [
                    {'find_by_path', 1, fun(_K) ->
                        {ok, #{<<"scope">> => <<"moment">>, <<"scope_ref">> => <<"555">>}}
                    end}
                ]},
                {moment_ds, [{'get_post', 1, fun(555) -> {error, not_found} end}]}
            ],
            fun() ->
                ?assertEqual({error, forbidden}, attach_logic:view_url(7, <<"u1/m555/a.png">>))
            end
        )
    ).

%% ===================================================================
%% view_url：not_found 与 fail-closed
%% ===================================================================

view_url_denies_when_not_found_test_() ->
    ?WITH_MECKS(
        [{attachment_ds, [{'find_by_path', 1, fun(_K) -> {error, not_found} end}]}],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(1, <<"u2/file/a.png">>))
        end
    ).

view_url_fails_closed_on_query_error_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [{'find_by_path', 1, fun(_K) -> {error, db_timeout} end}]},
            {elib_oss, [{'presign_get_for_key', 3, fun(_B, _K, _E) -> {ok, <<"https://sig">>} end}]}
        ],
        fun() ->
            ?assertEqual({error, forbidden}, attach_logic:view_url(1, <<"u1/file/a.png">>)),
            ?assertEqual(0, meck:num_calls(elib_oss, presign_get_for_key, 3))
        end
    ).

%% assert_gateway_url（gateway 票据 URL 断言：host=127.0.0.1 +
%% path=/api/v1/attachment/content + ticket= 可 verify）已随 V3 下载直连
%% （B01 冻结合同 §1/§2）退役删除：受限 scope 不再签下载票据，
%% attachment_download_ticket:issue/issue_web 在 src/ 零调用方；
%% content 端点仅存票据兑换排空窗口（attachment_download_handler）。

soft_deleted_group_and_channel_downloads_are_denied_test_() ->
    Secret = <<"synthetic-deleted-attachment-secret">>,
    ?WITH_MECKS(
        [
            {config_ds, [{'env', 2, fun(jwt_key, _) -> Secret end}]},
            {attachment_ds, [
                {'find_by_path', 1, fun(Key) ->
                    {ok, #{<<"scope">> => Key, <<"status">> => -1}}
                end}
            ]}
        ],
        fun() ->
            lists:foreach(
                fun(Scope) ->
                    ?assertEqual({error, forbidden}, attach_logic:view_url(7, Scope)),
                    {ok, Ticket} = attachment_download_ticket:issue(7, Scope, Secret),
                    ?assertEqual({error, forbidden}, attach_logic:download(Ticket))
                end,
                [<<"group">>, <<"channel">>]
            )
        end
    ).

%% ===================================================================
%% W2-01（C10 S3-only）：V5 新会话 presign 按 register 冻结位置快照直接签
%% S3 presigned PUT——capability/gateway 正文通道已退役。
%% ===================================================================

presign_v5_session_issues_gateway_capability_test_() ->
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {register_content_pin, 2, fun
                    (
                        <<"u789/file/original.png">>,
                        #{
                            <<"version">> := 1,
                            <<"sha256">> := Sha,
                            <<"size_bytes">> := <<"30">>,
                            <<"mime">> := <<"image/png">>
                        }
                    ) ->
                        ?assertEqual(binary:copy(<<"a">>, 64), Sha),
                        ok;
                    (_, _) ->
                        {error, content_mismatch}
                end}
            ]},
            {attach_pending_repo, [
                {'register_v5', 6, fun(_K, _B, _S, _U, _C, _R) ->
                    {ok, #{
                        session_state => <<"registered">>,
                        object_key => <<"u789/file/original.png">>,
                        storage_driver => <<"garage">>,
                        storage_namespace => <<"fixture-ns">>,
                        storage_container => <<"fixture">>,
                        storage_locator_sha256 => binary:copy(<<"a">>, 64),
                        client_upload_id => <<"0f0e0d0c-1111-2222-3333-444455556666">>,
                        deadline => 1893460000,
                        expires_at => 1893456000
                    }}
                end}
            ]},
            {attachment_storage, [
                {'session_location', 1, fun(<<"u789/file/original.png">>) ->
                    {ok, #{
                        driver => garage,
                        namespace => <<"fixture-ns">>,
                        container => <<"fixture">>,
                        key => <<"u789/file/original.png">>,
                        endpoint => <<"https://fixture-s3">>,
                        root_id => fixture_root,
                        locator_digest => binary:copy(<<"a">>, 64),
                        mime => <<"image/png">>
                    }}
                end},
                {'presign_put_snapshot', 3, fun(Snap, <<"image/png">>, Ttl) ->
                    ?assertEqual(garage, maps:get(driver, Snap)),
                    ?assert(Ttl > 0),
                    {ok, <<"https://fixture-s3/signed-put">>}
                end}
            ]}
        ],
        fun presign_v5_gateway_body/0
    ).

presign_v5_gateway_body() ->
    with_garage_env(fun() ->
        Cid = <<"0f0e0d0c-1111-2222-3333-444455556666">>,
        {ok, Data} = attach_logic:presign(
            789, <<"a.png">>, <<"image/png">>, <<"private">>, undefined, Cid
        ),
        ?assertEqual(<<"https://fixture-s3/signed-put">>, maps:get(<<"put_url">>, Data)),
        ?assertEqual(<<"s3_put">>, maps:get(<<"transport">>, Data)),
        ?assertEqual(Cid, maps:get(<<"client_upload_id">>, Data)),
        ?assertEqual(<<"u789/file/original.png">>, maps:get(<<"object_key">>, Data)),
        ?assertEqual(false, maps:is_key(<<"gateway">>, Data)),
        Declare = fun(Sha, Size) ->
            attach_logic:presign(
                789, <<"a.png">>, <<"image/png">>, <<"private">>, undefined, Cid, Sha, Size
            )
        end,
        Digest = binary:copy(<<"a">>, 64),
        ?assertMatch({ok, _}, Declare(Digest, <<"30">>)),
        ?assertEqual({error, receipt_conflict}, Declare(Digest, <<"31">>)),
        ?assertEqual({error, invalid_receipt}, Declare(Digest, undefined)),
        ?assertEqual({error, invalid_receipt}, Declare(<<"broken">>, <<"30">>)),
        ?assertEqual({error, invalid_receipt}, Declare(Digest, <<"9999999999">>)),
        ?assertEqual(2, meck:num_calls(attachment_storage, presign_put_snapshot, '_')),
        %% expires_at 是登记冻结值，不是底层重新计时
        ?assertEqual(1893456000, maps:get(<<"expires_at">>, Data)),
        ?assertEqual(false, maps:is_key(<<"upload_capability">>, Data))
    end).
