%%% @doc EB-07 企业附件闭环的 eunit 套件（plan §EB-07 的门 `make eunit t=eb_asset_tests`）。
%%%
%%% 结构：
%%%   * A01..A06 各一个 test，直接复用集成场景
%%%     （`test/features/enterprise_business/application/asset/eb_asset_it_scenarios.erl`），
%%%     失败时把「哪个子断言红了」以 `[ASSERT-FAIL ...]` 明细打出来；
%%%   * 另有若干**窄口径单元断言**：单位边界（retain_until 的 ms/秒 不对称）、
%%%     上传凭证的不透明性与防篡改、mime/size/hash 校验 fail-closed、
%%%     cleanup 的跳过分类 —— 它们把上面场景依赖的前提单独钉死。
%%%
%%% 边界（硬约束）：合成租户 + **本地替身**对象存储。对象存储侧结论口径固定为
%%% `adapter_contract_verified_locally; real_garage_acceptance=NOT_RUN`。
-module(eb_asset_tests).

-include_lib("eunit/include/eunit.hrl").
-export([garage_begin/0, garage_end/1]).

%% 场景超时：A05/A06 有多条真实 PG 往返 + 加密凭证派生，默认 5s 不够。
-define(SCENARIO_TIMEOUT, 180).

asset_test_() ->
    {setup, fun setup/0, fun cleanup_db/1, fun cases/1}.

setup() ->
    Result = setup_db(),
    case Result of
        {ok, _} ->
            Previous = eb_pg_test_fixture:select_asset_stub(),
            PreviousJwt = application:get_env(imboy, jwt_key),
            try
                Registry = eb_pg_test_fixture:install_asset_registry(),
                ok = application:set_env(imboy, jwt_key, <<"synthetic-eb-asset-test-key-only">>),
                %% content 端点边缘视图 fail-closed：edge_base()/base_url() 皆空 →
                %% 未配置基址时 fail-closed；本套件供给专用基址（勿依赖宿主 env）。
                {asset_stub, Previous, Registry, PreviousJwt, Result}
            catch
                Class:Reason:Stack ->
                    try
                        cleanup_db(Result)
                    after
                        eb_pg_test_fixture:restore_asset_store(Previous)
                    end,
                    erlang:raise(Class, Reason, Stack)
            end;
        _ ->
            Result
    end.

setup_db() ->
    eunit_runner:eunit_setup_with_db().

cleanup_db({asset_stub, Previous, Registry, PreviousJwt, Result}) ->
    try
        cleanup_db(Result)
    after
        try
            eb_pg_test_fixture:restore_asset_registry(Registry)
        after
            try
                eb_pg_test_fixture:restore_asset_store(Previous)
            after
                case PreviousJwt of
                    undefined -> application:unset_env(imboy, jwt_key);
                    {ok, Key} -> application:set_env(imboy, jwt_key, Key)
                end
            end
        end
    end;
cleanup_db({ok, Conn}) ->
    _ = eb_asset_object_stub:reset(),
    eunit_runner:eunit_cleanup_db(Conn);
cleanup_db(_Other) ->
    ok.

cases({asset_stub, _Previous, _Registry, _PreviousJwt, Result}) ->
    cases(Result);
cases({ok, _Conn}) ->
    [
        {timeout, ?SCENARIO_TIMEOUT, fun acceptance_a01/0},
        {timeout, ?SCENARIO_TIMEOUT, fun acceptance_a02/0},
        {timeout, ?SCENARIO_TIMEOUT, fun acceptance_a03/0},
        {timeout, ?SCENARIO_TIMEOUT, fun acceptance_a04/0},
        {timeout, ?SCENARIO_TIMEOUT, fun acceptance_a05/0},
        {timeout, ?SCENARIO_TIMEOUT, fun acceptance_a06/0},
        {timeout, 60, fun unit_retain_until_seconds_boundary/0},
        {timeout, 60, fun unit_upload_ref_is_opaque_and_bound_to_scope/0},
        {timeout, 60, fun unit_upload_ref_expiry_is_enforced/0},
        {timeout, 60, fun unit_mime_size_hash_validation_is_fail_closed/0},
        {timeout, 60, fun unit_cleanup_classifies_skips/0},
        {timeout, 60, fun stub_rejects_same_size_overwrite/0},
        {timeout, 60, fun csb02s_d6_visitor_presign_put_confirm_positive/0},
        {timeout, 60, fun csb02s_d6_visitor_scope_negatives/0},
        %% BE-S01b：访客 content proxy 的 contact 分支 + 绑定作用域门
        {timeout, 60, fun bes01b_visitor_content_linked_positive/0},
        {timeout, 60, fun bes01b_visitor_content_binding_negatives/0},
        %% W2-02：confirm 幂等重放 + asset_id 恢复（不要求持久化 upload_ref）
        {timeout, 60, fun w202_confirm_replay_idempotent_active/0},
        {timeout, 60, fun w202_confirm_by_asset_id_recovery/0},
        %% V5.5 收尾（W2-02 confirmed-content-immutable EB 叶；real-Garage）：
        %% seat / visitor_session 主体各 5 场景；缺 W202_GARAGE_* 时逐用例 skip
        %%（描述符仍列出，计数可见、不空转）。
        eb_garage_seat_old_capability_put_b_case(),
        eb_garage_seat_overwrite_between_stat_and_confirm_case(),
        eb_garage_seat_inflight_same_content_after_confirm_case(),
        eb_garage_seat_hash_mismatch_no_confirm_case(),
        eb_garage_seat_crash_after_pin_before_put_resume_case(),
        eb_garage_widget_old_capability_put_b_case(),
        eb_garage_widget_overwrite_between_stat_and_confirm_case(),
        eb_garage_widget_inflight_same_content_after_confirm_case(),
        eb_garage_widget_hash_mismatch_no_confirm_case(),
        eb_garage_widget_crash_after_pin_before_put_resume_case()
    ];
cases(_Skipped) ->
    %% 裸 {skip,_} 从 instantiator 返回是非法 descriptor（eunit 报
    %% "bad test descriptor" 并致 halt(2)），列表包裹才是合法跳过形态。
    [{skip, "asset suite requires the scratch database connection"}].

%% ===================================================================
%% A01..A06（复用集成场景；逐条把子断言明细打在失败信息里）
%% ===================================================================

acceptance_a01() -> run_acceptance(<<"EB-07-A01">>).
acceptance_a02() -> run_acceptance(<<"EB-07-A02">>).
acceptance_a03() -> run_acceptance(<<"EB-07-A03">>).
acceptance_a04() -> run_acceptance(<<"EB-07-A04">>).
acceptance_a05() -> run_acceptance(<<"EB-07-A05">>).
acceptance_a06() -> run_acceptance(<<"EB-07-A06">>).

run_acceptance(Id) ->
    case eb_asset_it_scenarios:run(Id) of
        {ok, Passed} ->
            ?assert(Passed > 0),
            ok;
        {error, {Failed, Passed, Failures}} ->
            ?assertEqual(
                {Id, 0, []},
                {Id, Failed, Failures}
            ),
            %% 子断言明细的兜底输出（上面断言必然失败，这里是给日志的可读来源）
            ?debugFmt("~s: ~p/~p 子断言失败: ~p", [Id, Failed, Passed + Failed, Failures]),
            ok
    end.

%% ===================================================================
%% CSB-02S D6：访客（visit token contact 主体）附件作用域分支
%% ===================================================================

%% @doc 访客 presign → PUT → confirm 全流水：actor = 令牌 contact
%%（组织域主体），企业面 member 校验不参与也不放宽。
csb02s_d6_visitor_presign_put_confirm_positive() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Contact = maps:get(contact_id, Scope),
        Payload = <<"d6-visitor-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>,
        Params = #{
            workspace_id => Ws,
            conversation_id => Conv,
            mime => <<"text/plain">>,
            size_bytes => byte_size(Payload),
            object_hash => eb_asset_it_lib:sha256_hex(Payload),
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope),
            upload_ttl_seconds => 900
        },
        {ok, Presign} = enterprise_business_facade:request_presign(Org, Params),
        Ref = maps:get(upload_ref, Presign),
        AssetId = maps:get(asset_id, Presign),
        %% PUT（访客主体；凭证 uploader 逐字比对 contact）。
        {ok, _} = eb_asset_app:put_object(Org, #{
            workspace_id => Ws,
            conversation_id => Conv,
            upload_ref => Ref,
            payload => Payload,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        %% confirm（重新鉴权仍走访客分支）。
        {ok, Confirmed} = eb_asset_stub_confirmation:confirm(Org, #{
            workspace_id => Ws,
            upload_ref => Ref,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        ?assertEqual(active, maps:get(status, Confirmed)),
        ?assert(eb_asset_it_lib:object_present(Org, Ws, AssetId))
    after
        _ = eb_asset_object_stub:reset()
    end.

%% @doc 访客作用域负例：contact 与会话不符（403 面）；member/contact 双主体
%% 同时出现（作用域形状不成立）。
csb02s_d6_visitor_scope_negatives() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Payload = <<"d6-neg-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>,
        Base = #{
            workspace_id => Ws,
            conversation_id => Conv,
            mime => <<"text/plain">>,
            size_bytes => byte_size(Payload),
            object_hash => eb_asset_it_lib:sha256_hex(Payload),
            key_ref => eb_asset_it_lib:key_ref(Scope),
            upload_ttl_seconds => 900
        },
        %% ① 冒名 contact：presign 直接拒（403 面，非 500）。
        {error, {forbidden, contact_scope_mismatch}} =
            enterprise_business_facade:request_presign(Org, Base#{actor_contact_id => 1}),
        %% ② 双主体同时出现 = 形状不成立（422）。
        ?assertMatch(
            {error, {invalid_argument, {presign_scope, _}}},
            enterprise_business_facade:request_presign(
                Org,
                Base#{actor_contact_id => maps:get(contact_id, Scope), actor_user_id => 42}
            )
        ),
        %% ③ 无任何主体 = 形状不成立（422，既有行为不回归）。
        ?assertMatch(
            {error, {invalid_argument, {presign_scope, _}}},
            enterprise_business_facade:request_presign(Org, Base)
        )
    after
        _ = eb_asset_object_stub:reset()
    end.

%% ===================================================================
%% BE-S01b：访客 content proxy（contact 分支 + conversation 绑定作用域门）
%% ===================================================================

%% @doc 正向：linked（绑消息）资产经「conversation 绑定门 + contact 会话
%% 归属门」读出——视图是白名单投影（字节 + 完整性摘要），零 URL/object key。
bes01b_visitor_content_linked_positive() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Contact = maps:get(contact_id, Scope),
        MsgId = eb_asset_it_lib:seed_message(Scope, Contact),
        Payload = <<"s01b-linked-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>,
        AssetId = bes01b_visitor_upload(Scope, Conv, Contact, MsgId, Payload),
        %% C08 起访客下载票据要求完整访客身份（session/token/installation 均
        %% 正整数，生产由 CS 会话服务端派生）；本用例与 conversation_id 同为
        %% 服务端派生事实的仿真——边缘 authorize 回放不在本用例范围。
        VisId = eb_pg_test_fixture:id(),
        {ok, View} =
            enterprise_business_facade:content_stream(Org, #{
                workspace_id => Ws,
                asset_id => AssetId,
                %% 绑定作用域（生产由 CS 会话服务端派生）：必须 == 资产行。
                conversation_id => Conv,
                visitor_session_id => VisId,
                visitor_token_id => VisId + 1,
                visitor_installation_id => VisId + 2,
                actor_contact_id => Contact
            }),
        %% V3-17：正文读链切边缘——视图是 302 redirect（自家边缘 URL），
        %% 不再携带字节 body；mime/object_hash 元数据投影保持。
        Redirect = maps:get(redirect_url, View),
        ?assert(is_binary(Redirect) andalso byte_size(Redirect) > 0),
        ?assertEqual(<<"text/plain">>, maps:get(mime, View)),
        %% 红线：视图零存储侧引用（key / URL 不在白名单投影里）。
        ?assertNot(maps:is_key(object_key, View)),
        ?assertEqual(
            eb_asset_it_lib:sha256_hex(Payload), maps:get(object_hash, View)
        )
    after
        _ = eb_asset_object_stub:reset()
    end.

%% @doc 负例（PG oracle）：
%%   ① confirmed_unbound（message_id NULL）不出访客内容面（not_found）；
%%   ② 声明 conversation 与资产行不符（跨会话）⇒ not_found（不枚举）；
%%   ③ 既有成员路径不传 conversation_id ⇒ 绑定门不生效（行为不回归）。
bes01b_visitor_content_binding_negatives() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Contact = maps:get(contact_id, Scope),
        Payload = <<"s01b-neg-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>,
        UnboundId = bes01b_visitor_upload(Scope, Conv, Contact, undefined, Payload),
        MsgId = eb_asset_it_lib:seed_message(Scope, Contact),
        LinkedId = bes01b_visitor_upload(Scope, Conv, Contact, MsgId, Payload),
        %% ① unbound：访客 404（attachment-state-machine：linked 才出访客面）。
        {error, not_found} =
            enterprise_business_facade:content_stream(Org, #{
                workspace_id => Ws,
                asset_id => UnboundId,
                conversation_id => Conv,
                actor_contact_id => Contact
            }),
        %% ② 跨会话声明：逐字不等 ⇒ not_found（与不存在同答案，不枚举）。
        {error, not_found} =
            enterprise_business_facade:content_stream(Org, #{
                workspace_id => Ws,
                asset_id => LinkedId,
                conversation_id => Conv + 1,
                actor_contact_id => Contact
            }),
        %% ③ 成员路径（不传绑定键）：绑定门不生效——linked 资产照常读出
        %%（成员门 = active + 会话经办，既有 A05 e2e 已覆盖其授权面）。
        {ok, _} =
            enterprise_business_facade:content_stream(Org, #{
                workspace_id => Ws,
                asset_id => UnboundId,
                actor_user_id => maps:get(actor_user_id, Scope)
            })
    after
        _ = eb_asset_object_stub:reset()
    end.

%% 访客全流水上传（presign → PUT → confirm）；MsgId = undefined 时为 unbound。
bes01b_visitor_upload(Scope, Conv, Contact, MsgId, Payload) ->
    {Org, Ws} = eb_asset_it_lib:tenant(Scope),
    Base = #{
        workspace_id => Ws,
        conversation_id => Conv,
        mime => <<"text/plain">>,
        size_bytes => byte_size(Payload),
        object_hash => eb_asset_it_lib:sha256_hex(Payload),
        actor_contact_id => Contact,
        key_ref => eb_asset_it_lib:key_ref(Scope),
        upload_ttl_seconds => 900
    },
    Params =
        case MsgId of
            undefined -> Base;
            _ -> Base#{message_id => MsgId}
        end,
    {ok, Presign} = enterprise_business_facade:request_presign(Org, Params),
    Ref = maps:get(upload_ref, Presign),
    {ok, _} = eb_asset_app:put_object(Org, #{
        workspace_id => Ws,
        conversation_id => Conv,
        upload_ref => Ref,
        payload => Payload,
        actor_contact_id => Contact,
        key_ref => eb_asset_it_lib:key_ref(Scope)
    }),
    {ok, Confirmed} =
        eb_asset_stub_confirmation:confirm(Org, #{
            workspace_id => Ws,
            upload_ref => Ref,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
    ?assertEqual(active, maps:get(status, Confirmed)),
    maps:get(asset_id, Confirmed).

%% ===================================================================
%% 窄口径单元断言
%% ===================================================================

%% @doc `retain_until` 的**单位不对称**必须被显式钉住：
%% 元数据写入参数是**毫秒**（`eb_pg_asset_meta` 的 `to_timestamp($n/1000)`），
%% 而 `fetch_asset` / `fetch_message` 回读是**秒**（`eb_pg_store_sql:to_unix/1`）。
%% 用例层的公共边界统一用**秒**（与消息侧一致），写入时按毫秒传。
unit_retain_until_seconds_boundary() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Id = eb_pg_test_fixture:id(),
        TargetSec = eb_asset_it_lib:now_sec() + 3600,
        {ok, _} = eb_asset_store:insert_asset(Org, Ws, #{
            id => Id,
            object_hash => eb_asset_it_lib:sha256_hex(<<"unit-boundary">>),
            mime => <<"text/plain">>,
            size_bytes => 12,
            retain_until => TargetSec * 1000
        }),
        {ok, Row} = eb_asset_store:fetch_asset(Org, Ws, Id),
        %% 回读是秒：与写入的秒值一致（±2s 容差仅用于跨秒边界）
        ReadBack = maps:get(retain_until, Row),
        ?assert(is_integer(ReadBack)),
        ?assert(abs(ReadBack - TargetSec) =< 2),
        ?assert(ReadBack < TargetSec * 1000)
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

%% @doc 上传凭证的不透明性 + 作用域绑定 + 防篡改。
unit_upload_ref_is_opaque_and_bound_to_scope() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Actor = maps:get(actor_user_id, Scope),
        KeyRef = eb_asset_it_lib:key_ref(Scope),
        Payload = <<"unit-upload-ref">>,
        {ok, Presign} = eb_asset_it_lib:facade_presign(Scope, Actor, #{
            conversation_id => Conv,
            mime => <<"text/plain">>,
            size_bytes => byte_size(Payload),
            object_hash => eb_asset_it_lib:sha256_hex(Payload)
        }),
        Ref = maps:get(upload_ref, Presign),
        ?assert(is_binary(Ref)),
        %% 不透明：既不是 URL，也不含对象 key
        ?assertEqual(nomatch, binary:match(Ref, <<"://">>)),
        AssetId = maps:get(asset_id, Presign),
        ?assertEqual(
            nomatch,
            binary:match(Ref, eb_asset_it_lib:object_key(Org, Ws, AssetId))
        ),
        %% 篡改一个字节 → 必须打不开（fail-closed，不得静默放行）
        Tampered = tamper(Ref),
        ?assertNotEqual(Ref, Tampered),
        ?assertMatch(
            {error, _},
            eb_asset_app:put_object(Org, #{
                workspace_id => Ws,
                actor_user_id => Actor,
                conversation_id => Conv,
                upload_ref => Tampered,
                payload => Payload,
                key_ref => KeyRef
            })
        ),
        %% 换租户重放 → 必须失败（AAD 绑定 Org/Workspace/会话）
        ?assertMatch(
            {error, _},
            eb_asset_app:put_object(maps:get(other_org_id, Scope), #{
                workspace_id => maps:get(other_workspace_id, Scope),
                actor_user_id => Actor,
                conversation_id => Conv,
                upload_ref => Ref,
                payload => Payload,
                key_ref => KeyRef
            })
        )
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

%% @doc 凭证过期必须被拒（注入式时钟：直接构造一个已过期的凭证不足以复现，
%% 故用 `upload_ttl_seconds => -1` 让签发即过期）。
unit_upload_ref_expiry_is_enforced() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Actor = maps:get(actor_user_id, Scope),
        Payload = <<"unit-expired-ref">>,
        {ok, Presign} = eb_asset_it_lib:facade_presign(Scope, Actor, #{
            conversation_id => Conv,
            mime => <<"text/plain">>,
            size_bytes => byte_size(Payload),
            object_hash => eb_asset_it_lib:sha256_hex(Payload),
            upload_ttl_seconds => -1
        }),
        ?assertMatch(
            {error, expired_upload_ref},
            eb_asset_app:put_object(Org, #{
                workspace_id => Ws,
                actor_user_id => Actor,
                conversation_id => Conv,
                upload_ref => maps:get(upload_ref, Presign),
                payload => Payload,
                key_ref => eb_asset_it_lib:key_ref(Scope)
            })
        )
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

%% @doc mime / size / hash 三条输入校验都必须 fail-closed。
unit_mime_size_hash_validation_is_fail_closed() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        Actor = maps:get(actor_user_id, Scope),
        Conv = maps:get(conversation_id, Scope),
        Base = #{conversation_id => Conv, object_hash => eb_asset_it_lib:sha256_hex(<<"x">>)},
        %% 不在白名单的 mime
        ?assertMatch(
            {error, {invalid_mime, _}},
            eb_asset_it_lib:facade_presign(Scope, Actor, Base#{
                mime => <<"application/x-evil">>, size_bytes => 1
            })
        ),
        %% size 为 0 / 负数
        ?assertMatch(
            {error, {invalid_size_bytes, _}},
            eb_asset_it_lib:facade_presign(Scope, Actor, Base#{
                mime => <<"text/plain">>, size_bytes => 0
            })
        ),
        %% 超过上限
        ?assertMatch(
            {error, {invalid_size_bytes, _}},
            eb_asset_it_lib:facade_presign(Scope, Actor, Base#{
                mime => <<"text/plain">>, size_bytes => 512 * 1024 * 1024
            })
        ),
        %% 哈希形态非法（不是 64 位小写 hex）
        ?assertMatch(
            {error, {invalid_object_hash, _}},
            eb_asset_it_lib:facade_presign(Scope, Actor, #{
                conversation_id => Conv,
                mime => <<"text/plain">>,
                size_bytes => 4,
                object_hash => <<"NOT-A-SHA256">>
            })
        ),
        %% 缺哈希
        ?assertMatch(
            {error, {invalid_object_hash, _}},
            eb_asset_it_lib:facade_presign(Scope, Actor, #{
                conversation_id => Conv, mime => <<"text/plain">>, size_bytes => 4
            })
        )
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

%% @doc cleanup 的跳过分类：未超时 / 已确认 / 取不到 各归各的原因（不靠数字总数）。
unit_cleanup_classifies_skips() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Actor = maps:get(actor_user_id, Scope),
        Fresh = eb_asset_it_lib:seed_pending(Scope, Actor, <<"unit-cleanup-fresh">>, fresh),
        {ok, Active, _} = eb_asset_it_lib:upload_and_confirm(
            Scope, Actor, <<"unit-cleanup-active">>
        ),
        Unknown = eb_pg_test_fixture:id(),
        {ok, Result} = eb_asset_app:cleanup_pending(Org, #{
            workspace_id => Ws,
            asset_ids => [Fresh, Active, Unknown],
            ttl_seconds => 3600
        }),
        ?assertEqual([], maps:get(deleted, Result)),
        Skipped = maps:get(skipped, Result),
        ?assertEqual(not_expired, element(2, lists:keyfind(Fresh, 1, Skipped))),
        ?assertEqual(not_pending, element(2, lists:keyfind(Active, 1, Skipped))),
        ?assertEqual(not_found, element(2, lists:keyfind(Unknown, 1, Skipped)))
    after
        eb_pg_test_fixture:cleanup(Scope)
    end.

%% ===================================================================
%% 辅助
%% ===================================================================

%% 翻转**中部**一个 base64 字符，得到「同长度但内容不同」的伪造凭证。
%%
%% 为什么不是末位：token 末位常是 `=` 填充，而 base64 解码器会忽略末字符的
%% 非有效位 —— 首版测试翻末位时被判据「放行」过，即那条断言**不 load-bearing**。
%% 中部字符一定落在有效位里，翻转必然改变解码后的字节。
tamper(Bin) when byte_size(Bin) > 4 ->
    Pos = byte_size(Bin) div 2,
    <<Head:Pos/binary, Char, Tail/binary>> = Bin,
    Flip =
        case Char of
            $A -> $B;
            _ -> $A
        end,
    <<Head/binary, Flip, Tail/binary>>.

%% ===================================================================
%% W2-02：confirm 幂等重放 + asset_id 恢复（不要求持久化 upload_ref）
%% ===================================================================

stub_rejects_same_size_overwrite() ->
    Scope = eb_asset_it_lib:new_scope(),
    eb_asset_it_lib:with_scope(Scope, fun(_) ->
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Actor = maps:get(actor_user_id, Scope),
        Id = eb_asset_it_lib:seed_pending(Scope, Actor, <<"stub-integrity">>, fresh),
        Key = eb_pg_asset_meta:object_key(Org, Ws, Id),
        Prefix = eb_asset_object_stub:key_prefix(Org, Ws),
        {ok, #{bytes := <<Byte, Rest/binary>>}} = eb_asset_object_stub:get(Key, Prefix),
        ok = eb_asset_object_stub:put(Key, <<(Byte bxor 1), Rest/binary>>, #{}),
        Params = #{workspace_id => Ws, actor_user_id => Actor, asset_id => Id},
        ?assertEqual(
            {error, object_proof_required}, eb_asset_stub_confirmation:confirm(Org, Params)
        ),
        ?assertEqual(pending_confirm, eb_asset_it_lib:asset_status(Org, Ws, Id))
    end).

%% @doc 重放：已 active 资产的 confirm 返回与首确认相同的视图（同一
%% asset id、status=active），不再视为 conflict；跃迁/审计只在首确认一次。
w202_confirm_replay_idempotent_active() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Contact = maps:get(contact_id, Scope),
        Payload = <<"w202-replay-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>,
        Base = #{
            workspace_id => Ws,
            conversation_id => Conv,
            mime => <<"text/plain">>,
            size_bytes => byte_size(Payload),
            object_hash => eb_asset_it_lib:sha256_hex(Payload),
            key_ref => eb_asset_it_lib:key_ref(Scope),
            upload_ttl_seconds => 900
        },
        {ok, Presign} = enterprise_business_facade:request_presign(
            Org, Base#{actor_contact_id => Contact}
        ),
        Ref = maps:get(upload_ref, Presign),
        AssetId = maps:get(asset_id, Presign),
        {ok, _} = eb_asset_app:put_object(Org, #{
            workspace_id => Ws,
            conversation_id => Conv,
            upload_ref => Ref,
            payload => Payload,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        ConfirmParams = #{
            workspace_id => Ws,
            upload_ref => Ref,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        },
        {ok, First} = eb_asset_stub_confirmation:confirm(Org, ConfirmParams),
        ?assertEqual(AssetId, maps:get(asset_id, First)),
        ?assertEqual(active, maps:get(status, First)),
        %% 100 次重放：同一 asset 视图（幂等成功，非 conflict）
        lists:foreach(
            fun(_) ->
                {ok, Replay} = eb_asset_stub_confirmation:confirm(Org, ConfirmParams),
                ?assertEqual(
                    maps:get(asset_id, First), maps:get(asset_id, Replay)
                )
            end,
            lists:seq(1, 100)
        )
    after
        _ = eb_asset_object_stub:reset()
    end.

%% @doc 恢复：响应丢失后仅凭授权 asset_id（无 upload_ref）confirm 成功；
%% 字节完整性仍以行派生 claims + 真实内容校验为准。
w202_confirm_by_asset_id_recovery() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Contact = maps:get(contact_id, Scope),
        Payload = <<"w202-recover-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>,
        Base = #{
            workspace_id => Ws,
            conversation_id => Conv,
            mime => <<"text/plain">>,
            size_bytes => byte_size(Payload),
            object_hash => eb_asset_it_lib:sha256_hex(Payload),
            key_ref => eb_asset_it_lib:key_ref(Scope),
            upload_ttl_seconds => 900
        },
        {ok, Presign} = enterprise_business_facade:request_presign(
            Org, Base#{actor_contact_id => Contact}
        ),
        Ref = maps:get(upload_ref, Presign),
        AssetId = maps:get(asset_id, Presign),
        {ok, _} = eb_asset_app:put_object(Org, #{
            workspace_id => Ws,
            conversation_id => Conv,
            upload_ref => Ref,
            payload => Payload,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        %% 不带 upload_ref：仅 workspace_id + asset_id + 主体
        {ok, Recovered} = eb_asset_stub_confirmation:confirm(Org, #{
            workspace_id => Ws,
            asset_id => AssetId,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        ?assertEqual(active, maps:get(status, Recovered)),
        %% 恢复后再以原 ref 重放：同一视图（同 id 幂等）
        {ok, Replay} = eb_asset_stub_confirmation:confirm(Org, #{
            workspace_id => Ws,
            upload_ref => Ref,
            actor_contact_id => Contact,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        ?assertEqual(maps:get(asset_id, Recovered), maps:get(asset_id, Replay))
    after
        _ = eb_asset_object_stub:reset()
    end.

-define(EB_GARAGE_TIMEOUT, 120).

%% ===================================================================
%% V5.5 real-Garage named tests（生成器：环境门 + 超时预算）
%% ===================================================================

eb_garage_seat_old_capability_put_b_case() ->
    eb_garage_named(fun eb_garage_seat_old_capability_put_b/0).

eb_garage_seat_overwrite_between_stat_and_confirm_case() ->
    eb_garage_named(fun eb_garage_seat_overwrite_between_stat_and_confirm/0).

eb_garage_seat_inflight_same_content_after_confirm_case() ->
    eb_garage_named(fun eb_garage_seat_inflight_same_content_after_confirm/0).

eb_garage_seat_hash_mismatch_no_confirm_case() ->
    eb_garage_named(fun eb_garage_seat_hash_mismatch_no_confirm/0).

eb_garage_seat_crash_after_pin_before_put_resume_case() ->
    eb_garage_named(fun eb_garage_seat_crash_after_pin_before_put_resume/0).

eb_garage_widget_old_capability_put_b_case() ->
    eb_garage_named(fun eb_garage_widget_old_capability_put_b/0).

eb_garage_widget_overwrite_between_stat_and_confirm_case() ->
    eb_garage_named(fun eb_garage_widget_overwrite_between_stat_and_confirm/0).

eb_garage_widget_inflight_same_content_after_confirm_case() ->
    eb_garage_named(fun eb_garage_widget_inflight_same_content_after_confirm/0).

eb_garage_widget_hash_mismatch_no_confirm_case() ->
    eb_garage_named(fun eb_garage_widget_hash_mismatch_no_confirm/0).

eb_garage_widget_crash_after_pin_before_put_resume_case() ->
    eb_garage_named(fun eb_garage_widget_crash_after_pin_before_put_resume/0).

%% 环境门：W202_GARAGE_* 齐备 ⇒ 带超时的真实用例；缺 ⇒ 可见 skip（不静默）。
eb_garage_named(Fun) ->
    case garage_ready() of
        true ->
            {timeout, ?EB_GARAGE_TIMEOUT, Fun};
        false ->
            {skip,
                "W202_GARAGE_* not exported; real-garage EB confirmed-byte "
                "cases not run"}
    end.

garage_ready() ->
    case
        {
            os:getenv("W202_GARAGE_ENDPOINT"),
            os:getenv("W202_GARAGE_ACCESS_KEY"),
            os:getenv("W202_GARAGE_SECRET_KEY")
        }
    of
        {EP, AK, SK} when EP =/= false, AK =/= false, SK =/= false ->
            true;
        _ ->
            false
    end.

%% ===================================================================
%% 用例体：seat / widget 同构，主体种类由 Kind 参数化
%% ===================================================================

eb_garage_seat_old_capability_put_b() ->
    eb_garage_with_scope(seat, old_capability_put_b).

eb_garage_seat_overwrite_between_stat_and_confirm() ->
    eb_garage_with_scope(seat, overwrite_between_stat_and_confirm).

eb_garage_seat_inflight_same_content_after_confirm() ->
    eb_garage_with_scope(seat, inflight_same_content_after_confirm).

eb_garage_seat_hash_mismatch_no_confirm() ->
    eb_garage_with_scope(seat, hash_mismatch_no_confirm).

eb_garage_seat_crash_after_pin_before_put_resume() ->
    eb_garage_with_scope(seat, crash_after_pin_before_put_resume).

eb_garage_widget_old_capability_put_b() ->
    eb_garage_with_scope(widget, old_capability_put_b).

eb_garage_widget_overwrite_between_stat_and_confirm() ->
    eb_garage_with_scope(widget, overwrite_between_stat_and_confirm).

eb_garage_widget_inflight_same_content_after_confirm() ->
    eb_garage_with_scope(widget, inflight_same_content_after_confirm).

eb_garage_widget_hash_mismatch_no_confirm() ->
    eb_garage_with_scope(widget, hash_mismatch_no_confirm).

eb_garage_widget_crash_after_pin_before_put_resume() ->
    eb_garage_with_scope(widget, crash_after_pin_before_put_resume).

%% 每测试自建 fixture：合成租户 + garage 注入；after 中先恢复 app env 再清 DB。
eb_garage_with_scope(Kind, Scenario) ->
    Scope = eb_asset_it_lib:new_scope(),
    Saved = garage_begin(),
    %% finalize（e9e77aca7）与 confirm 的 head_content（9f440ed33）新增
    %% verify_location 字节校验。本套件以真 Garage + 独立 scan_confirmed
    %% 做字节裁决（overwrite 场景仍断言扫描拒绝、无 proof、状态不推进），
    %% 此处补 ok 桩让 finalize 走到既有断言。容错并发 meck。
    WPStarted =
        try
            ok = meck:new(attachment_worker_port, [passthrough, no_link]),
            true
        catch
            error:{already_started, _} -> false
        end,
    ok = meck:expect(attachment_worker_port, verify_location, fun(_Loc, _Sha, _Size) -> ok end),
    try
        Visitor =
            case Kind of
                widget -> eb_garage_seed_visitor(Scope);
                _ -> undefined
            end,
        try
            eb_garage_scenario(Kind, Scenario, Scope#{garage_visitor => Visitor})
        after
            eb_garage_cleanup_visitor(Visitor)
        end
    after
        garage_end(Saved),
        _ = eb_pg_test_fixture:cleanup(Scope),
        case WPStarted of
            true -> meck:unload(attachment_worker_port);
            false -> ok
        end
    end.

%% direct-v1 widget 主体需要真实 visitor_session 链（scope lock 按表核实）。
eb_garage_seed_visitor(Scope) ->
    {Org, Ws} = eb_asset_it_lib:tenant(Scope),
    Contact = maps:get(contact_id, Scope),
    Conv = maps:get(conversation_id, Scope),
    Installation = eb_pg_test_fixture:id(),
    Token = eb_pg_test_fixture:id(),
    Session = eb_pg_test_fixture:id(),
    PublicId = <<"eb-garage-visitor-", (integer_to_binary(Installation))/binary>>,
    Digest = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    ok = eb_pg_test_fixture:exec(
        <<
            "INSERT INTO customer_service_widget_installation"
            " (id,organization_id,public_widget_id,display_name,consent_version,status)"
            " VALUES ($1,$2,$3,'eb-garage-visitor','1','active')"
        >>,
        [Installation, Org, PublicId]
    ),
    ok = eb_pg_test_fixture:exec(
        <<
            "INSERT INTO customer_service_visit_token"
            " (id,organization_id,contact_id,token_digest,expires_at,widget_installation_id)"
            " VALUES ($1,$2,$3,$4,now()+interval '1 hour',$5)"
        >>,
        [Token, Org, Contact, Digest, Installation]
    ),
    ok = eb_pg_test_fixture:exec(
        <<
            "INSERT INTO customer_service_session"
            " (id,organization_id,workspace_id,contact_id,conversation_id,status,visit_token_id)"
            " VALUES ($1,$2,$3,$4,$5,'queued',$6)"
        >>,
        [Session, Org, Ws, Contact, Conv, Token]
    ),
    #{installation_id => Installation, token_id => Token, session_id => Session}.

eb_garage_cleanup_visitor(undefined) ->
    ok;
eb_garage_cleanup_visitor(#{
    installation_id := Installation,
    token_id := Token,
    session_id := Session
}) ->
    _ = eb_pg_test_fixture:exec(
        <<"DELETE FROM customer_service_session WHERE id=$1">>, [Session]
    ),
    _ = eb_pg_test_fixture:exec(
        <<"DELETE FROM customer_service_visit_token WHERE id=$1">>, [Token]
    ),
    _ = eb_pg_test_fixture:exec(
        <<"DELETE FROM customer_service_widget_installation WHERE id=$1">>, [Installation]
    ),
    ok.

%% -------------------------------------------------------------------
%% 场景 1：old_capability_put_b —— confirm 后旧 capability（V3 direct
%% presigned PUT）携带不同字节 B 被存储校验拒绝；即使旧地址仍可触达，
%% 确认对象的字节与资产 hash 仍是 A。
%% -------------------------------------------------------------------
eb_garage_scenario(Kind, old_capability_put_b, Scope) ->
    PayloadA = eb_garage_payload(<<"oldcap-A">>),
    Sess = eb_garage_open_confirmed_session(Scope, Kind, PayloadA),
    #{
        org := Org,
        ws := Ws,
        asset_id := AssetId,
        bucket := Bucket,
        key := Key,
        sha := ShaA
    } = Sess,
    PayloadB = eb_garage_payload(<<"oldcap-B">>),
    %% ① 旧 capability 的预签名 URL 绑定 A 的 checksum header；携带 B
    %%    字节发送时存储端拒绝（不覆盖 A 的 staging/target）。
    {ok, PutStatus} = eb_garage_direct_put_status(Sess, PayloadB),
    ?assert(PutStatus >= 400 andalso PutStatus < 500),
    %% ② 确认后再用同一 attempt 重放 confirm：幂等回同一 active asset。
    {ok, Replay} = eb_garage_confirm_with_proof(Sess),
    ?assertEqual(AssetId, maps:get(asset_id, Replay)),
    ?assertEqual(active, maps:get(status, Replay)),
    ?assertEqual(ShaA, eb_asset_it_lib:asset_hash(Org, Ws, AssetId)),
    ?assertEqual(1, eb_garage_attachment_count(Key)),
    %% ③ 已确认读取面仍只服务 A（signed GET 返回精确 A 字节且无签名拒）。
    ok = eb_garage_assert_content(Sess, PayloadA, ShaA),
    %% ④ staging 对象字节未被 B 覆盖（仍为 A 或此前不存在）。
    case eb_garage_attempt_source_key(Sess) of
        {ok, SourceKey} ->
            case elib_oss:object_sha256(Bucket, SourceKey) of
                {ok, ShaNow, _} -> ?assertEqual(ShaA, ShaNow);
                {error, not_found} -> ok
            end;
        {error, _} ->
            ok
    end,
    %% ⑤ 确认字节裁决（target 物理 winner）：仍是 A。
    {ok, SessionRow} = eb_asset_store:direct_session_row(Key),
    PhysicalKey = maps:get(<<"storage_physical_key">>, SessionRow),
    {ok, ShaTarget, _} = elib_oss:object_sha256(Bucket, PhysicalKey),
    ?assertEqual(ShaA, ShaTarget);
%% -------------------------------------------------------------------
%% 场景 2：overwrite_between_stat_and_confirm —— stat 与 confirm 之间
%% staging 对象字节被覆盖 ⇒ finalize 后独立内容 Worker 扫描真实字节
%% 拒绝签发 proof；资产无法 bind 为 active，状态不推进。
%% -------------------------------------------------------------------
eb_garage_scenario(Kind, overwrite_between_stat_and_confirm, Scope) ->
    Unique = integer_to_binary(eb_pg_test_fixture:id()),
    PayloadA = <<"ovw-A-", Unique/binary>>,
    PayloadB = <<"ovw-B-", Unique/binary>>,
    ?assertEqual(byte_size(PayloadA), byte_size(PayloadB)),
    Sess = eb_garage_open_and_put_session(Scope, Kind, PayloadA),
    #{
        org := Org,
        ws := Ws,
        asset_id := AssetId,
        bucket := Bucket,
        key := Key
    } = Sess,
    {ok, SourceKey} = eb_garage_attempt_source_key(Sess),
    %% stat：staging 对象在场（HEAD 只证元数据）。
    {ok, #{size := _}} = elib_oss:head_object(Bucket, SourceKey),
    %% stat 与 confirm 之间带外覆盖 staging 字节（同 size，绕过 HEAD/size 门）。
    ok = elib_oss:put_object(Bucket, SourceKey, PayloadB, <<"text/plain">>),
    {ok, ShaNow0, _} = elib_oss:object_sha256(Bucket, SourceKey),
    ?assertEqual(eb_asset_it_lib:sha256_hex(PayloadB), ShaNow0),
    %% 本场景专测「stat 后字节被换」由独立内容 Worker 扫描（scan_external）
    %% 裁决。V3.2 起 finalize 在 copy_ok 后也经 verify_location 校验 candidate，
    %% 会把同 size 覆写提前拒为 direct_attempt_rejected；这里局部桩
    %% verify_location=ok 让 finalize 仍走 copy+pin→proof_pending 原路径，
    %% 使断言继续钉在扫描层（scan_external 真跑，读到 target 的 B 字节）。
    ok = meck:new(attachment_worker_port, [passthrough, no_link]),
    ok = meck:expect(attachment_worker_port, verify_location, fun(_, _, _) -> ok end),
    try
        %% confirm 首调用触发 finalize（copy+pin），因缺独立 worker proof 停在
        %% proof_pending；真实内容 Worker 扫描 target 发现字节 != 声明 hash A。
        {error, proof_pending} = eb_garage_direct_confirm(Sess),
        ?assertMatch(
            {error, _},
            eb_asset_direct:scan_confirmed(
                Key, <<"text/plain">>, crypto:strong_rand_bytes(32), 30000
            )
        ),
        %% 无 proof 记录；bind 不能完成、资产保持 pending_confirm；再次 confirm
        %% 仍 proof_pending（不会推进 active）。
        ?assertEqual({error, proof_pending}, eb_asset_store:direct_proof(Org, Ws, AssetId)),
        ?assertEqual({error, proof_pending}, eb_garage_direct_confirm(Sess)),
        ?assertEqual(pending_confirm, eb_asset_it_lib:asset_status(Org, Ws, AssetId)),
        %% 字节裁决：扫描到的真实字节就是被换上的 B。
        {ok, SessionRow} = eb_asset_store:direct_session_row(Key),
        PhysicalKey = maps:get(<<"storage_physical_key">>, SessionRow),
        {ok, ShaNow, _} = elib_oss:object_sha256(Bucket, PhysicalKey),
        ?assertEqual(eb_asset_it_lib:sha256_hex(PayloadB), ShaNow)
    after
        meck:unload(attachment_worker_port)
    end;
%% -------------------------------------------------------------------
%% 场景 3：inflight_same_content_after_confirm —— confirm 后同内容在途
%% 重写不改变已确认字节，confirm 幂等回读同一 asset id。
%% -------------------------------------------------------------------
eb_garage_scenario(Kind, inflight_same_content_after_confirm, Scope) ->
    PayloadA = eb_garage_payload(<<"infl-A">>),
    Sess = eb_garage_open_confirmed_session(Scope, Kind, PayloadA),
    #{
        org := Org,
        ws := Ws,
        asset_id := AssetId,
        bucket := Bucket,
        key := Key,
        sha := ShaA
    } = Sess,
    {ok, SourceKey} = eb_garage_attempt_source_key(Sess),
    %% 确认后同字节在途重写（幂等内容，不构成新版本）。
    ok = elib_oss:put_object(Bucket, SourceKey, PayloadA, <<"text/plain">>),
    {ok, Replay} = eb_garage_confirm_with_proof(Sess),
    ?assertEqual(AssetId, maps:get(asset_id, Replay)),
    ?assertEqual(active, maps:get(status, Replay)),
    %% DB：行 hash 与状态不变；恰有一条 live winner attachment。
    ?assertEqual(ShaA, eb_asset_it_lib:asset_hash(Org, Ws, AssetId)),
    ?assertEqual(active, eb_asset_it_lib:asset_status(Org, Ws, AssetId)),
    ?assertEqual(1, eb_garage_attachment_count(Key)),
    ok = eb_garage_assert_content(Sess, PayloadA, ShaA);
%% -------------------------------------------------------------------
%% 场景 4：hash_mismatch_no_confirm —— 声明(A)与内容(B) hash 不匹配 ⇒
%% 存储端 checksum 准入即拒（不落对象），confirm 稳定失败、无 active。
%% -------------------------------------------------------------------
eb_garage_scenario(Kind, hash_mismatch_no_confirm, Scope) ->
    PayloadA = eb_garage_payload(<<"hm-A">>),
    Sess = eb_garage_direct_open_unput(Scope, Kind, PayloadA),
    #{
        org := Org,
        ws := Ws,
        asset_id := AssetId,
        bucket := Bucket,
        key := Key
    } = Sess,
    PayloadB = eb_garage_payload(<<"hm-B">>),
    %% ① 声明(A)与内容(B)不匹配：预签名 URL 绑定 A 的 checksum header，
    %%    存储端在写入时拒绝（4xx）。
    {ok, PutStatus} = eb_garage_direct_put_status(Sess, PayloadB),
    ?assert(PutStatus >= 400 andalso PutStatus < 500),
    %% ② DB：无对象、无 attachment/winner。
    ?assertEqual(0, eb_garage_attachment_count(Key)),
    %% ③ confirm：对象从未落盘 ⇒ 复制源缺失，attempt 被拒、资产不推进。
    ?assertMatch({error, _}, eb_garage_direct_confirm(Sess)),
    ?assertEqual(pending_confirm, eb_asset_it_lib:asset_status(Org, Ws, AssetId)),
    ?assertEqual(0, eb_garage_attachment_count(Key)),
    %% ④ 字节裁决：staging 对象从未存在；target 亦不存在。
    {ok, SourceKey} = eb_garage_attempt_source_key(Sess),
    {error, not_found} = elib_oss:object_sha256(Bucket, SourceKey);
%% -------------------------------------------------------------------
%% 场景 5：crash_after_pin_before_put_resume —— 会话已登记且 capability
%% 已签发（attempt/pin 已提交）但对象 PUT 未发生 ⇒ confirm 稳定失败；
%% 续期获取新 attempt + 真 PUT 后 confirm 成功且 asset id 幂等。
%% -------------------------------------------------------------------
eb_garage_scenario(Kind, crash_after_pin_before_put_resume, Scope) ->
    PayloadA = eb_garage_payload(<<"crash-A">>),
    Sess0 = eb_garage_direct_open_unput(Scope, Kind, PayloadA),
    #{
        org := Org,
        ws := Ws,
        asset_id := AssetId,
        bucket := Bucket,
        key := Key,
        sha := ShaA
    } = Sess0,
    %% 崩溃窗口：会话登记/attempt + capability 已落库，PUT 未发生。
    ?assertEqual(pending_confirm, eb_asset_it_lib:asset_status(Org, Ws, AssetId)),
    {ok, SourceKey0} = eb_garage_attempt_source_key(Sess0),
    {error, not_found} = elib_oss:object_sha256(Bucket, SourceKey0),
    %% confirm：对象缺失 ⇒ 稳定失败（attempt 被拒）；状态不推进、attachment 无行。
    ?assertMatch({error, _}, eb_garage_direct_confirm(Sess0)),
    ?assertEqual(pending_confirm, eb_asset_it_lib:asset_status(Org, Ws, AssetId)),
    ?assertEqual(0, eb_garage_attachment_count(Key)),
    %% 恢复：续期签发新 attempt/capability，真实 PUT 后 confirm 带 proof 成功。
    {ok, Sess1} = eb_garage_direct_renew(Sess0),
    ?assertNotEqual(maps:get(attempt_id, Sess0), maps:get(attempt_id, Sess1)),
    ok = eb_garage_direct_put_ok(Sess1, PayloadA),
    {ok, Confirmed} = eb_garage_confirm_with_proof(Sess1),
    ?assertEqual(AssetId, maps:get(asset_id, Confirmed)),
    ?assertEqual(active, maps:get(status, Confirmed)),
    %% asset id 幂等：重放 confirm 返回同一主行 id。
    {ok, Replay} = eb_garage_confirm_with_proof(Sess1),
    ?assertEqual(AssetId, maps:get(asset_id, Replay)),
    ?assertEqual(1, eb_garage_attachment_count(Key)),
    ok = eb_garage_assert_content(Sess1, PayloadA, ShaA).

%% ===================================================================
%% Garage 注入 helper（套件本地；不改 eb_pg_test_fixture，口径同
%% attachment_lifecycle_v5_confirm_pg_tests:garage_apply/0）
%% ===================================================================

%% 保存三键旧值 → 置 garage 对象存储 + 注入 imboy.garage / garage 存储根。
%% 返回值交 garage_end/1 原样恢复（undefined ⇒ unset）。
garage_begin() ->
    Saved = [
        {eb_asset_object_store, application:get_env(imboy, eb_asset_object_store)},
        {attachment_storage_registry, application:get_env(imboy, attachment_storage_registry)},
        {garage, application:get_env(imboy, garage)}
    ],
    ok = application:set_env(imboy, eb_asset_object_store, garage),
    try
        garage_apply_registry(),
        Saved
    catch
        Class:Reason:Stack ->
            garage_restore(Saved),
            erlang:raise(Class, Reason, Stack)
    end.

garage_end(Saved) ->
    garage_restore(Saved).

garage_restore(Saved) ->
    [
        case Value of
            undefined -> application:unset_env(imboy, Key);
            {ok, V} -> application:set_env(imboy, Key, V)
        end
     || {Key, Value} <- Saved
    ],
    ok.

%% W202_GARAGE_* → imboy.garage + 版本化 registry 追加 garage 根，
%% enterprise 上传 namespace 指向该根（EB registration_location 只查此键）。
%% endpoint/container 与 imboy.garage 同源，满足 frozen_location 的
%% garage 一致性复核（attachment_storage:snapshot/4）。
%% 普通车道（seat_send 等）无 W202：fallback TALK_RECORD_PRIVATE_GARAGE_CONFIG
%% JSON（harness talk_garage_env 注入，五键同构），再 fallback A0_*（桶名
%% talk-record-relay 与 talk 车道一致）；全缺仍 no_go fail-closed。
garage_apply_registry() ->
    {EP, Bucket, AK, SK} = garage_conn(),
    ok = application:set_env(imboy, garage, #{
        endpoint => EP,
        bucket => Bucket,
        access_key => AK,
        secret_key => SK
    }),
    Registry = attachment_storage:registry(),
    Roots = maps:get(roots, Registry, #{}),
    Uploads = maps:get(upload_namespaces, Registry, #{}),
    Namespace =
        <<"eb-garage-", (binary:encode_hex(crypto:strong_rand_bytes(12), lowercase))/binary>>,
    ok = application:set_env(imboy, attachment_storage_registry, Registry#{
        roots =>
            Roots#{
                Namespace => #{
                    driver => <<"garage">>,
                    namespace => Namespace,
                    endpoint => EP,
                    container => Bucket
                }
            },
        upload_namespaces => Uploads#{<<"enterprise">> => Namespace}
    }).

garage_env(Name) ->
    case os:getenv(Name) of
        false -> erlang:error({no_go, required_resource_missing, Name});
        "" -> erlang:error({no_go, required_resource_missing, Name});
        Value -> list_to_binary(Value)
    end.

%% 连接四元组：W202_GARAGE_*（attv5 独占车道）→ TALK_RECORD_PRIVATE_GARAGE_CONFIG
%% JSON（talk 普通车道）→ A0_*（真 Garage gate 车道）。
garage_conn() ->
    case os:getenv("W202_GARAGE_ENDPOINT") of
        EP when EP =/= false, EP =/= "" ->
            {
                list_to_binary(EP),
                garage_env("W202_GARAGE_BUCKET"),
                garage_env("W202_GARAGE_ACCESS_KEY"),
                garage_env("W202_GARAGE_SECRET_KEY")
            };
        _ ->
            case os:getenv("TALK_RECORD_PRIVATE_GARAGE_CONFIG") of
                Path when Path =/= false, Path =/= "" ->
                    {ok, B} = file:read_file(Path),
                    #{<<"endpoint">> := E, <<"bucket">> := Bk} = J = jsone:decode(B),
                    {
                        E,
                        Bk,
                        maps:get(<<"access_key">>, J),
                        maps:get(<<"secret_key">>, J)
                    };
                _ ->
                    {
                        garage_env("A0_ENDPOINT"),
                        <<"talk-record-relay">>,
                        garage_env("A0_AK"),
                        garage_env("A0_SK")
                    }
            end
    end.

%% ===================================================================
%% 会话 / 收据 fixture（走产品入口；seat=member、widget=contact/visitor_session）
%% ===================================================================

%% 主体种类 → 请求参数 + 登记快照 subject。widget 走 direct-v1 时，
%% direct_subject/3 需要完整访客身份（session/token/installation）。
eb_garage_actor_params(seat, Scope) ->
    {Org, _Ws} = eb_asset_it_lib:tenant(Scope),
    Actor = maps:get(actor_user_id, Scope),
    Params = #{actor_user_id => Actor},
    Subject = #{
        <<"kind">> => <<"seat">>,
        <<"principal">> => integer_to_binary(Actor),
        <<"org_id">> => integer_to_binary(Org)
    },
    {Params, Subject};
eb_garage_actor_params(widget, Scope) ->
    {Org, _Ws} = eb_asset_it_lib:tenant(Scope),
    Contact = maps:get(contact_id, Scope),
    #{
        installation_id := InstallationId,
        token_id := TokenId,
        session_id := SessionId
    } = maps:get(garage_visitor, Scope),
    VsId = integer_to_binary(SessionId),
    Params = #{
        actor_contact_id => Contact,
        visitor_session_id => VsId,
        visitor_token_id => TokenId,
        visitor_installation_id => InstallationId
    },
    Subject = #{
        <<"kind">> => <<"visitor_session">>,
        <<"principal">> => integer_to_binary(Contact),
        <<"org_id">> => integer_to_binary(Org),
        <<"session_id">> => VsId,
        <<"token_id">> => TokenId,
        <<"installation_id">> => InstallationId
    },
    {Params, Subject}.

%% V3 direct-v1 presign（operation=register）→ 已登记并签发 capability；未 PUT。
eb_garage_direct_open_unput(Scope, Kind, Payload) ->
    {Org, Ws} = eb_asset_it_lib:tenant(Scope),
    Conv = maps:get(conversation_id, Scope),
    {AP, _Subject} = eb_garage_actor_params(Kind, Scope),
    Cid = elib_uuid:gen_v7(),
    Hash = eb_asset_it_lib:sha256_hex(Payload),
    {ok, Presign} =
        enterprise_business_facade:request_presign(
            Org,
            AP#{
                workspace_id => Ws,
                conversation_id => Conv,
                mime => <<"text/plain">>,
                size_bytes => byte_size(Payload),
                object_hash => Hash,
                client_upload_id => Cid,
                upload_ttl_seconds => 900,
                operation => <<"register">>,
                key_ref => eb_asset_it_lib:key_ref(Scope)
            }
        ),
    ?assertEqual(<<"GRANTED">>, maps:get(session_state, Presign)),
    ?assertEqual(<<"GRANTED">>, maps:get(direct_state, Presign)),
    Key = maps:get(object_key, Presign),
    AssetId = eb_garage_asset_id_from_key(Key),
    #{
        kind => Kind,
        scope => Scope,
        org => Org,
        ws => Ws,
        conv => Conv,
        actor_params => AP,
        cid => Cid,
        asset_id => AssetId,
        bucket => elib_oss:get_bucket(<<"private">>),
        key => Key,
        attempt_id => maps:get(attempt_id, Presign),
        upload => maps:get(upload, Presign),
        payload => Payload,
        sha => Hash
    }.

eb_garage_asset_id_from_key(Key) ->
    binary_to_integer(lists:last(binary:split(Key, <<"/">>, [global]))).

eb_garage_attempt_source_key(Sess) ->
    #{key := Key, attempt_id := Attempt} = Sess,
    case
        elib_pg:one(
            <<
                "SELECT source_key FROM attach_direct_attempt"
                " WHERE object_key=$1 AND attempt_no=$2"
            >>,
            [Key, Attempt]
        )
    of
        {ok, #{<<"source_key">> := SourceKey}} -> {ok, SourceKey};
        Other -> {error, Other}
    end.

eb_garage_direct_headers(Upload) ->
    Required = maps:get(required_headers, Upload),
    [{binary_to_list(K), binary_to_list(V)} || {K, V} <- maps:to_list(Required)].

eb_garage_direct_put_status(Sess, Payload) ->
    Upload = maps:get(upload, Sess),
    Url = maps:get(url, Upload),
    Headers = eb_garage_direct_headers(Upload),
    case
        httpc:request(
            put,
            {binary_to_list(Url), Headers, "text/plain", Payload},
            [{timeout, 30000}, {autoredirect, false}],
            [{body_format, binary}]
        )
    of
        {ok, {{_, Status, _}, _, _}} -> {ok, Status};
        {error, Reason} -> {error, Reason};
        Other -> {error, Other}
    end.

eb_garage_direct_put_ok(Sess, Payload) ->
    case eb_garage_direct_put_status(Sess, Payload) of
        {ok, Status} when Status >= 200, Status < 300 -> ok;
        Other -> erlang:error({direct_put_failed, Other})
    end.

%% direct-v1 presign + 真 Garage PUT（A 字节落 staging）；状态停在 pending_confirm。
eb_garage_open_and_put_session(Scope, Kind, Payload) ->
    Sess = eb_garage_direct_open_unput(Scope, Kind, Payload),
    ok = eb_garage_direct_put_ok(Sess, Payload),
    Bucket = maps:get(bucket, Sess),
    {ok, SourceKey} = eb_garage_attempt_source_key(Sess),
    {ok, ShaA, _} = elib_oss:object_sha256(Bucket, SourceKey),
    ?assertEqual(maps:get(sha, Sess), ShaA),
    Sess.

%% direct-v1 confirm（带 attempt 的 finalize/bind；首次返回 proof_pending）。
eb_garage_direct_confirm(Sess) ->
    #{
        org := Org,
        ws := Ws,
        conv := Conv,
        actor_params := AP,
        key := Key,
        attempt_id := Attempt,
        scope := Scope
    } = Sess,
    enterprise_business_facade:confirm_asset(
        Org,
        AP#{
            workspace_id => Ws,
            conversation_id => Conv,
            object_key => Key,
            attempt_id => Attempt,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }
    ).

%% confirm + 测试持有的独立 worker proof（与 eb_direct_test_support 同口径）。
eb_garage_confirm_with_proof(Sess) ->
    case eb_garage_direct_confirm(Sess) of
        {error, proof_pending} ->
            #{
                org := Org,
                ws := Ws,
                conv := Conv,
                key := Key,
                sha := Sha
            } = Sess,
            ok = eb_direct_test_support:record_scan_proof(Org, Ws, Conv, Key, Sha),
            eb_garage_direct_confirm(Sess);
        Result ->
            Result
    end.

%% presign + PUT + confirm（首确认成功，status=active）。
eb_garage_open_confirmed_session(Scope, Kind, Payload) ->
    Sess = eb_garage_open_and_put_session(Scope, Kind, Payload),
    {ok, Confirmed} = eb_garage_confirm_with_proof(Sess),
    ?assertEqual(active, maps:get(status, Confirmed)),
    ?assertEqual(maps:get(asset_id, Sess), maps:get(asset_id, Confirmed)),
    Sess.

%% 续期（renew a new attempt for the same direct session）。
eb_garage_direct_renew(Sess) ->
    #{
        org := Org,
        ws := Ws,
        conv := Conv,
        actor_params := AP,
        key := Key,
        scope := Scope
    } = Sess,
    case
        enterprise_business_facade:request_session_renew(
            Org,
            AP#{
                workspace_id => Ws,
                conversation_id => Conv,
                object_key => Key,
                key_ref => eb_asset_it_lib:key_ref(Scope)
            }
        )
    of
        {ok, Renewed} when is_map(Renewed) ->
            case
                {
                    maps:get(upload, Renewed, undefined),
                    maps:get(attempt_id, Renewed, undefined)
                }
            of
                {Upload, Attempt} when is_map(Upload), is_integer(Attempt) ->
                    {ok, Sess#{attempt_id => Attempt, upload => Upload}};
                _ ->
                    {error, {invalid_renew_view, Renewed}}
            end;
        Other ->
            Other
    end.

%% 已确认对象经 content_stream 签名 GET 仍返回精确 A 字节（无签名 403）。
eb_garage_assert_content(Sess, Payload, ShaA) ->
    #{
        org := Org,
        ws := Ws,
        asset_id := AssetId,
        actor_params := AP
    } = Sess,
    {ok, Stream} =
        enterprise_business_facade:content_stream(
            Org, AP#{workspace_id => Ws, asset_id => AssetId}
        ),
    Url = maps:get(redirect_url, Stream),
    ok = eb_direct_test_support:assert_owned_direct_download(Url, Payload, ShaA),
    ?assertEqual(ShaA, maps:get(object_hash, Stream)),
    ok.

%% ===================================================================
%% 只读探针
%% ===================================================================

%% attachment 表行数：direct-v1 confirmed 行恰 1 条（path=逻辑对象 key）。
eb_garage_attachment_count(Key) ->
    eb_pg_test_fixture:scalar(
        <<"SELECT COUNT(*)::int AS n FROM attachment WHERE path=$1">>, [Key]
    ).

%% 场景载荷（marker + 合成 id，跨轮唯一）。
eb_garage_payload(Marker) ->
    <<Marker/binary, "-", (integer_to_binary(eb_pg_test_fixture:id()))/binary>>.
