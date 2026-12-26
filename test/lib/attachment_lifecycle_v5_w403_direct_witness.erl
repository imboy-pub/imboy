%%% W403 driver matrix 的 Direct V1 见证（ordinary / cs_widget 面）。
%%%
%%% multipart 通道 410 退役后，W403_V1_MIGRATION_AUDIT.md 要求把旧断言等价
%%% 表达到 Direct V1 attempt 链。本模块承载已迁叶的真实见证：读回主证据走
%%% 用户业务入口（存储层回读仅作补充），字节链走真实签名 staging PUT 与受限
%%% proof worker。未迁场景由矩阵走原链并如实保持失败。
-module(attachment_lifecycle_v5_w403_direct_witness).

-export([
    roundtrip/3,
    scenario/3,
    publish/4,
    publish/5
]).

-include_lib("eunit/include/eunit.hrl").

-define(F, attachment_w403_http_fixture).
%% 按调用方字节参数化的 widget 辅助（注册 / 确认链 / sealed 用例）。
-define(WH, attachment_lifecycle_v5_w403_widget_direct_helpers).
-define(BODY, <<"w403 original registered content">>).
-define(REPLACEMENT, <<"w403 replacement after observed bytes">>).

roundtrip(ordinary, S, Bytes) ->
    ordinary_direct_roundtrip(S, Bytes);
roundtrip(cs_widget, S, Bytes) ->
    widget_direct_roundtrip(S, Bytes).

%% A 类映射（W403_V1_MIGRATION_AUDIT.md「roundtrip」行）：退役 multipart
%% POST（410）→ Direct V1 attempt 链 register/declare/grant → 真实签名
%% staging PUT（直连 Garage，不经 BEAM）→ 服务端 finalize/copy → attempt
%% confirm。读回主证据走用户业务入口（view_url 归属鉴权签发后取字节）。
%% 发布点 = 协议 §1.2 direct_state CONFIRMED（「进入业务生命周期」）：由
%% finalize 的短事务落地（COPY_COMPLETED→PROOF_VERIFIED→attachment 行→
%% winner pin），故 finalize 前 view_url 业务码拒绝、finalize 后可读。
%% 旧断言「put 后存储层即可读」在 Direct V1 不适用（staging 不是发布物），
%% 等价替代 = CONFIRMED 后业务入口可读且字节一致；WINNER 存储回读仅作补充。
ordinary_direct_roundtrip(S, Bytes) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    W2:with_ordinary_direct_grant(S, Bytes, #{}, fun(Key, Attempt, _Hash, Url, Headers) ->
        ?assertEqual({ok, []}, winner_attempt_rows(Key)),
        ?assertMatch({unreadable, _}, ordinary_business_read(S, Key)),
        ?assertEqual(200, W2:garage_put_status(Url, Headers, Bytes)),
        ?assertMatch({unreadable, _}, ordinary_business_read(S, Key)),
        Done = W2:ordinary_direct_post(
            S, <<"finalize">>, #{object_key => Key, attempt_id => Attempt}
        ),
        ?assert(?F:success(Done)),
        #{<<"state">> := <<"CONFIRMED">>} = ?F:payload(Done),
        ?assertEqual({ok, Bytes}, ordinary_business_read(S, Key)),
        Checked = W2:ordinary_direct_post(S, <<"confirm">>, #{object_key => Key}),
        ?assert(?F:success(Checked)),
        ?assertEqual({ok, Bytes}, ordinary_business_read(S, Key)),
        %% 「确认后不得换体」（原 ?assertNot(success)）：同 attempt 签名能力
        %% 对换体字节被 provider 内容契约拒绝（签名绑定长度/校验 → 非 200；
        %% 审计映射「provider checksum reject or only staging mutation」）。
        ?assertNotEqual(200, W2:garage_put_status(Url, Headers, <<"different bytes">>)),
        ?assertEqual({ok, Bytes}, ordinary_business_read(S, Key)),
        ?assertEqual({ok, Bytes}, winner_read(Key))
    end).

%% C 类映射（W403_V1_MIGRATION_AUDIT.md「roundtrip」行）：widget 注册现返回
%% Direct V1 attempt 描述符（object_key/upload PUT 描述符/attempt_id），旧叶
%% 读 asset_id/upload_ref badkey。正向发布链与 sealed-body 正 witness 同源：
%% 真实签名 staging PUT→proof_pending→真实受限 worker→attempt confirm→
%% active。读回主证据走 widget 业务入口（GET .../assets/<id>/content）：
%% 访客主体只读已绑定到本会话消息的资产（eb_asset_app content_binding_gate
%% —— 仅 active 未发送按设计 not_found，不枚举），绑定走正常业务入口
%% （访客发送带 asset_ids 的消息）。旧「存储层回读」同 ordinary 口径降为补充。
widget_direct_roundtrip(S, Bytes) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    ?WH:with_widget_registration(S, garage, Bytes, fun(_Fixture, _Cid, Key, Grant) ->
        ?assertEqual({ok, []}, winner_attempt_rows(Key)),
        Asset = reserved_asset(Key),
        assert_widget_unreadable(S, Asset),
        {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
        ?assertEqual(200, W2:garage_put_status(Url, Headers, Bytes)),
        #{<<"attempt_id">> := Attempt} = Grant,
        ?assertEqual(409, maps:get(status, W2:widget_confirm(S, Key, Attempt))),
        assert_widget_unreadable(S, Asset),
        ?WH:assert_widget_direct_confirmation(S, Key, Grant, Bytes),
        assert_widget_unreadable(S, Asset),
        ?assert(?F:success(widget_send_asset(S, Asset))),
        assert_widget_readable(S, Asset, Bytes),
        %% 确认后不得换体：同 ordinary_direct_roundtrip（provider 内容契约拒）。
        ?assertNotEqual(200, W2:garage_put_status(Url, Headers, <<"different bytes">>)),
        assert_widget_readable(S, Asset, Bytes),
        ?assertEqual({ok, Bytes}, winner_read(Key))
    end).

%% 普通面用户读回入口：GET /api/v1/attachment/view_url?object_key=（归属
%% 鉴权后签短时 presigned GET），再按签发 URL 取字节。签发被拒 = 不可读。
ordinary_business_read(S, Key) ->
    Issued =
        ?F:request(
            S,
            get,
            <<"/api/v1/attachment/view_url?object_key=", Key/binary>>,
            <<>>,
            maps:get(ordinary_headers, S),
            <<"application/json">>
        ),
    case ?F:success(Issued) of
        false ->
            {unreadable, maps:get(status, Issued)};
        true ->
            #{<<"url">> := Url, <<"method">> := <<"GET">>} = ?F:payload(Issued),
            {ok, {{_, 200, _}, _, Body}} =
                httpc:request(
                    get,
                    {binary_to_list(Url), []},
                    [{timeout, 30000}, {autoredirect, false}],
                    [{body_format, binary}]
                ),
            {ok, Body}
    end.

%% Widget 用户读回入口：GET .../assets/<id>/content?installation_id=。
widget_business_read(S, Asset) ->
    Base = ?F:widget_path(S, <<"content">>),
    [PrefixPath, _] = binary:split(Base, <<"/content">>),
    AssetB = integer_to_binary(Asset),
    InstallB = integer_to_binary(maps:get(installation_id, S)),
    ?F:request(
        S,
        get,
        <<PrefixPath/binary, "/", AssetB/binary, "/content?installation_id=", InstallB/binary>>,
        <<>>,
        maps:get(widget_headers, S),
        <<"application/json">>
    ).

assert_widget_unreadable(S, Asset) ->
    ?assertMatch(#{status := St} when St =:= 403; St =:= 404, widget_business_read(S, Asset)).

%% 发布后的绑定入口（正常业务路由）：访客在本会话发送带 asset_ids 的附件
%% 消息 POST .../cs/widget/sessions/<id>/messages（cs_visit 令牌面）。
widget_send_asset(S, Asset) ->
    [SessionPath, _] = binary:split(?F:widget_path(S, <<"content">>), <<"/assets/">>),
    ?F:request(
        S,
        post,
        <<SessionPath/binary, "/messages">>,
        #{
            installation_id => maps:get(installation_id, S),
            client_msg_id => elib_uuid:gen_v7(),
            body => <<>>,
            asset_ids => [integer_to_binary(Asset)]
        },
        maps:get(widget_headers, S),
        <<"application/json">>
    ).

%% content 入口是有界鉴权壳（V3 下载直连）：302 的 Location 是冻结位置直签
%% 的 presigned GET。第一跳经 fixture 保留 evidence 观测，再按正常客户端
%% 行为跟随重定向取体——这才是用户实际能否回读的证据。
assert_widget_readable(S, Asset, Bytes) ->
    ?assertEqual(302, maps:get(status, widget_business_read(S, Asset))),
    ?assertEqual(Bytes, widget_follow_redirect(S, Asset)).

widget_follow_redirect(S, Asset) ->
    [SessionPath, _] = binary:split(?F:widget_path(S, <<"content">>), <<"/assets/">>),
    InstallB = integer_to_binary(maps:get(installation_id, S)),
    Path = <<
        SessionPath/binary,
        "/assets/",
        (integer_to_binary(Asset))/binary,
        "/content?installation_id=",
        InstallB/binary
    >>,
    Headers = [
        {binary_to_list(K), binary_to_list(V)}
     || {K, V} <- maps:to_list(maps:get(widget_headers, S))
    ],
    Url = binary_to_list(<<(maps:get(http_base, S))/binary, Path/binary>>),
    {ok, {{_, 200, _}, _, Body}} =
        httpc:request(
            get,
            {Url, Headers},
            [{timeout, 30000}, {autoredirect, true}],
            [{body_format, binary}]
        ),
    Body.

reserved_asset(Key) ->
    {ok, Rows} =
        elib_pg:query(
            <<
                "SELECT asset_id FROM enterprise_asset_direct_link "
                "WHERE object_key=$1 AND binding_state='reserved'"
            >>,
            [Key]
        ),
    ?assertMatch([#{<<"asset_id">> := _}], Rows),
    [#{<<"asset_id">> := Asset}] = Rows,
    Asset.

winner_attempt_rows(Key) ->
    elib_pg:query(
        <<
            "SELECT attempt_no, target_key, target_container FROM attach_direct_attempt "
            "WHERE object_key=$1 AND attempt_state='WINNER'"
        >>,
        [Key]
    ).

%% 补充证据：按 WINNER 行冻结的 target 位置做存储层回读。
winner_read(Key) ->
    {ok, Rows} = winner_attempt_rows(Key),
    ?assertMatch([#{<<"target_key">> := _, <<"target_container">> := _}], Rows),
    [#{<<"target_key">> := Target, <<"target_container">> := Container}] = Rows,
    attachment_storage_garage:read(<<"w403-garage">>, Container, Target).

%% ===================================================================
%% 场景对：ordinary + cs_widget 同名成对迁移
%% ===================================================================

%% 已迁场景返回可执行见证；not_migrated 由矩阵改走原链并如实保持失败
%% （410、badkey、屏障超时都不算通过）。
scenario(ordinary, S, confirm_old_put_different_bytes) ->
    fun() -> confirm_old(S, ordinary) end;
scenario(cs_widget, S, confirm_old_put_different_bytes) ->
    fun() -> confirm_old(S, cs_widget) end;
scenario(ordinary, S, provider_bypass_writer_denied) ->
    fun() -> bypass_denied(S, ordinary) end;
scenario(cs_widget, S, provider_bypass_writer_denied) ->
    fun() -> bypass_denied(S, cs_widget) end;
scenario(ordinary, S, max_supported_file_gateway_budget) ->
    fun() -> budget(S, ordinary) end;
scenario(cs_widget, S, max_supported_file_gateway_budget) ->
    fun() -> budget(S, cs_widget) end;
scenario(ordinary, S, stat_then_different_put) ->
    fun() -> stat_then(S, ordinary) end;
scenario(cs_widget, S, stat_then_different_put) ->
    fun() -> stat_then(S, cs_widget) end;
scenario(ordinary, S, inflight_same_bytes_after_confirm) ->
    fun() -> inflight(S, ordinary) end;
scenario(cs_widget, S, inflight_same_bytes_after_confirm) ->
    fun() -> inflight(S, cs_widget) end;
scenario(ordinary, S, put_paused_before_dispatch_until_expiry) ->
    fun() -> paused_expiry(S, ordinary) end;
scenario(cs_widget, S, put_paused_before_dispatch_until_expiry) ->
    fun() -> paused_expiry(S, cs_widget) end;
scenario(ordinary, S, same_key_different_worker_payload) ->
    fun() -> same_key(S, ordinary) end;
scenario(cs_widget, S, same_key_different_worker_payload) ->
    fun() -> same_key(S, cs_widget) end;
scenario(ordinary, S, disk_put_delete_lock_order_or_garage_expiry_fence) ->
    fun() -> expiry_fence(S, ordinary) end;
scenario(cs_widget, S, disk_put_delete_lock_order_or_garage_expiry_fence) ->
    fun() -> expiry_fence(S, cs_widget) end;
scenario(_, _, _) ->
    not_migrated.

%% 旧断言：confirm 作业在读到已存字节（stat）处暂停；期间对同一对象的换体
%% 写入被拒；释放后 confirm 成功；回读字节不变。Direct V1 的对应暂停点是
%% attempt 发包后的 Copy 转换（attach_direct_logic run_copy：copy_dispatch →
%% candidate 真 HEAD）。屏障在真实 copy_dispatch 发包前暂停（passthrough，
%% 不伪造 copy/HEAD 响应），期间放行一次真实换体 staging PUT：provider 内容
%% 契约拒收；释放后 finalize/confirm 成功，WINNER 与用户回读均为声明字节。
%% 「两请求真实交叠」以作业仍停在屏障内时换体 PUT 已完成来证明。
stat_then(S, Surface) ->
    gated_stat_then(S, Surface).

gated_stat_then(S, ordinary) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    W2:with_ordinary_direct_grant(S, ?BODY, #{}, fun(Key, Attempt, _Hash, Url, Headers) ->
        ?assertEqual(200, W2:garage_put_status(Url, Headers, ?BODY)),
        with_copy_gate(Key, fun(Gate) ->
            {Job, Ref} = start_step(fun() ->
                W2:ordinary_direct_post(
                    S, <<"finalize">>, #{object_key => Key, attempt_id => Attempt}
                )
            end),
            Worker = await_gate(Gate, Job),
            Competing = W2:garage_put_status(Url, Headers, ?REPLACEMENT),
            ?assertNotEqual(200, Competing),
            ?assert(is_process_alive(Worker)),
            Worker ! {w403_copy_release, Gate},
            Done = finish_step(Ref),
            ?assert(?F:success(Done)),
            #{<<"state">> := <<"CONFIRMED">>} = ?F:payload(Done),
            Checked = W2:ordinary_direct_post(S, <<"confirm">>, #{object_key => Key}),
            ?assert(?F:success(Checked)),
            ?assertEqual({ok, ?BODY}, ordinary_business_read(S, Key)),
            ?assertEqual({ok, ?BODY}, winner_read(Key))
        end)
    end);
gated_stat_then(S, cs_widget) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    ?WH:with_widget_registration(S, garage, ?BODY, fun(_Fixture, _Cid, Key, Grant) ->
        {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
        #{<<"attempt_id">> := Attempt} = Grant,
        ?assertEqual(200, W2:garage_put_status(Url, Headers, ?BODY)),
        Asset = reserved_asset(Key),
        %% widget 面胜者物化（staging→candidate copy）发生在首次 confirm 的
        %% BEAM 路径上（终验证据：confirm#1 ~346ms 内完成 copy，confirm#2
        %% 12ms 仅翻状态），故门挂首次 confirm。
        with_copy_gate(Key, fun(Gate) ->
            {Job, Ref} = start_step(fun() -> W2:widget_confirm(S, Key, Attempt) end),
            Worker = await_gate(Gate, Job),
            Competing = W2:garage_put_status(Url, Headers, ?REPLACEMENT),
            ?assertNotEqual(200, Competing),
            ?assert(is_process_alive(Worker)),
            Worker ! {w403_copy_release, Gate},
            Pending = finish_step(Ref),
            ?assertEqual(409, maps:get(status, Pending)),
            %% 门内恰一次 provider 写（本次 copy）；换体 PUT 零服务端写。
            ?assertEqual(1, copy_calls())
        end),
        run_widget_proof(Asset),
        ?assert(?F:success(W2:widget_confirm(S, Key, Attempt))),
        assert_widget_active(Key, Asset),
        ?assert(?F:success(widget_send_asset(S, Asset))),
        assert_widget_readable(S, Asset, ?BODY),
        ?assertEqual({ok, ?BODY}, winner_read(Key))
    end).

%% 旧断言：同一字节的写与 confirm 真实交叠；confirm 先收敛；放行后写侧
%% 结果为幂等成功或被拒，二者都不产生第二次 provider 写；回读字节不变。
%% 新证据：finalize/confirm 作业停在 copy 门内时，同体真实 staging PUT 已
%% 完成（结果如实记录：200=幂等重放、非 200=签名能力契约拒绝均不失败）；
%% 放行后发布链收敛；copy_dispatch 恰发生一次（竞争写零次服务端 provider
%% 写）；用户回读与 WINNER 均为声明字节。
inflight(S, Surface) ->
    gated_inflight(S, Surface).

gated_inflight(S, ordinary) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    W2:with_ordinary_direct_grant(S, ?BODY, #{}, fun(Key, Attempt, _Hash, Url, Headers) ->
        ?assertEqual(200, W2:garage_put_status(Url, Headers, ?BODY)),
        with_copy_gate(Key, fun(Gate) ->
            {Job, Ref} = start_step(fun() ->
                W2:ordinary_direct_post(
                    S, <<"finalize">>, #{object_key => Key, attempt_id => Attempt}
                )
            end),
            Worker = await_gate(Gate, Job),
            Racing = W2:garage_put_status(Url, Headers, ?BODY),
            emit_inflight(S, Racing),
            ?assert(is_process_alive(Worker)),
            Worker ! {w403_copy_release, Gate},
            Done = finish_step(Ref),
            ?assert(?F:success(Done)),
            Checked = W2:ordinary_direct_post(S, <<"confirm">>, #{object_key => Key}),
            ?assert(?F:success(Checked)),
            ?assertEqual(1, copy_calls()),
            ?assertEqual({ok, ?BODY}, ordinary_business_read(S, Key)),
            ?assertEqual({ok, ?BODY}, winner_read(Key))
        end)
    end);
gated_inflight(S, cs_widget) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    ?WH:with_widget_registration(S, garage, ?BODY, fun(_Fixture, _Cid, Key, Grant) ->
        {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
        #{<<"attempt_id">> := Attempt} = Grant,
        ?assertEqual(200, W2:garage_put_status(Url, Headers, ?BODY)),
        Asset = reserved_asset(Key),
        %% 门挂首次 confirm（物化点，见 gated_stat_then 注释）。
        with_copy_gate(Key, fun(Gate) ->
            {Job, Ref} = start_step(fun() -> W2:widget_confirm(S, Key, Attempt) end),
            Worker = await_gate(Gate, Job),
            Racing = W2:garage_put_status(Url, Headers, ?BODY),
            emit_inflight(S, Racing),
            ?assert(is_process_alive(Worker)),
            Worker ! {w403_copy_release, Gate},
            Pending = finish_step(Ref),
            ?assertEqual(409, maps:get(status, Pending)),
            %% 竞争同体写恰一次 provider 写（本次 copy）。
            ?assertEqual(1, copy_calls())
        end),
        run_widget_proof(Asset),
        ?assert(?F:success(W2:widget_confirm(S, Key, Attempt))),
        assert_widget_active(Key, Asset),
        ?assert(?F:success(widget_send_asset(S, Asset))),
        assert_widget_readable(S, Asset, ?BODY),
        ?assertEqual({ok, ?BODY}, winner_read(Key))
    end).

emit_inflight(S, Racing) ->
    io:format(user, "W403_INFLIGHT_SAME_BYTES ~s~n", [
        jsone:encode(#{
            leaf => maps:get(leaf, S, <<>>),
            racing_same_bytes_put_status => Racing
        })
    ]).

%% 旧断言：同 key 换 payload 的第二个写被拒、零 provider 写、原链确认后
%% 回读原字节。新证据（对齐审计行「对已在途 finalize 的竞争」）：finalize
%% 作业停在 copy 门内时，同 key 异体声明（不同 sha/size）不获得任何上传
%% 能力——败者没有 provider 写入口（状态码如实记录，不作为放行条件）；
%% 放行后原声明链收敛，门内恰一次 provider 写（本次 copy）；WINNER 唯一；
%% 用户回读与 WINNER 均为原声明字节。
same_key(S, ordinary) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    W2:with_ordinary_direct_grant(S, ?BODY, #{}, fun(Key, Attempt, _Hash, Url, Headers) ->
        ?assertEqual(200, W2:garage_put_status(Url, Headers, ?BODY)),
        with_copy_gate(Key, fun(Gate) ->
            {Job, Ref} = start_step(fun() ->
                W2:ordinary_direct_post(
                    S, <<"finalize">>, #{object_key => Key, attempt_id => Attempt}
                )
            end),
            Worker = await_gate(Gate, Job),
            Competing = W2:ordinary_direct_post(S, <<"declare">>, #{
                object_key => Key,
                sha256 => sha_hex(?REPLACEMENT),
                size_bytes => byte_size(?REPLACEMENT),
                mime => <<"text/plain">>
            }),
            ?assertNot(is_map_key(<<"url">>, ?F:payload(Competing))),
            io:format(user, "W403_SAME_KEY_REDECLARE ~s~n", [
                jsone:encode(#{
                    leaf => maps:get(leaf, S, <<>>),
                    loser_status => maps:get(status, Competing),
                    loser_capability_offered => false
                })
            ]),
            ?assert(is_process_alive(Worker)),
            Worker ! {w403_copy_release, Gate},
            Done = finish_step(Ref),
            ?assert(?F:success(Done)),
            ?assertEqual(1, copy_calls())
        end),
        Checked = W2:ordinary_direct_post(S, <<"confirm">>, #{object_key => Key}),
        ?assert(?F:success(Checked)),
        %% WINNER 唯一（winner_rows/1 内含 [_] 断言）。
        winner_rows(Key),
        ?assertEqual({ok, ?BODY}, ordinary_business_read(S, Key)),
        ?assertEqual({ok, ?BODY}, winner_read(Key))
    end);
same_key(S, cs_widget) ->
    ?WH:with_widget_registration(S, garage, ?BODY, fun(Fixture, Cid, Key, Grant) ->
        Competing = ?F:request(
            S,
            post,
            ?F:widget_path(S, <<"presign">>),
            #{
                mime => <<"text/plain">>,
                size_bytes => byte_size(?REPLACEMENT),
                object_hash => sha_hex(?REPLACEMENT),
                file_name => <<"w403.txt">>,
                client_upload_id => Cid,
                installation_id => maps:get(installation_id, S)
            },
            maps:get(widget_headers, S),
            <<"application/json">>
        ),
        ?assertEqual(409, maps:get(status, Competing)),
        ?assertMatch([_], cid_rows(Fixture, Cid)),
        ?WH:assert_widget_direct_confirmation(S, Key, Grant, ?BODY),
        Asset = linked_asset(Key),
        ?assert(?F:success(widget_send_asset(S, Asset))),
        assert_widget_readable(S, Asset, ?BODY),
        ?assertEqual({ok, ?BODY}, winner_read(Key))
    end).

%% 竞争声明被 409 拒后不产生第二 pending 行；仅原声明行存活。
cid_rows(Fixture, Cid) ->
    {ok, Rows} =
        elib_pg:query(
            <<"SELECT object_key FROM attach_pending WHERE client_upload_id::text=$1">>,
            [Cid]
        ),
    ?assertMatch([_], Rows),
    Fixture,
    Rows.

%% 旧断言（put_paused_before_dispatch_until_expiry）：写作业在派发前暂停，
%% 期间租约真实到期；放行后写失败、无投影、confirm 失败。Direct V1 的
%% 客户端 staging PUT 直连 provider、无服务端「派发前」暂停点（该暂停对象
%% 不存在），等价替代 = 客户端持写至真实短窗到期后才发：短窗经真实签名器
%% 前置（elib_s3_sign presign TTL 钉 2s，无行为伪造、无假时钟），到期由
%% 真 Garage 裁决（400 InvalidRequest Date is too old）；随后 finalize/
%% confirm 拒绝、业务入口不可读——「到期的能力不得产生投影」语义不变。
paused_expiry(S, Surface) ->
    expired_case(S, Surface, chain).

%% 旧断言（disk_put_delete_lock_order_or_garage_expiry_fence；V3-20 后 disk
%% 侧随驱动退役，仅剩 garage 签名过期栅栏）：到期签名被 provider 拒、
%% 会话冻结状态与声明完好、无投影。新证据同用短窗栅栏，断言重点放在
%% 会话侧状态（GRANTED/registered + 声明 sha 完好 + 无能力），不触发发布链。
expiry_fence(S, Surface) ->
    expired_case(S, Surface, fence).

expired_case(S, ordinary, Mode) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    with_short_garage_put_url(fun() ->
        W2:with_ordinary_direct_grant(S, ?BODY, #{}, fun(Key, _Attempt, Hash, Url, Headers) ->
            assert_expired_put_url(Url),
            %% 真实挂钟等待至签名窗过期（2s TTL + 裕量；无假时钟）。
            timer:sleep(3100),
            ?assertEqual(400, W2:garage_put_status(Url, Headers, ?BODY)),
            emit_expired(S, Mode, 400),
            case Mode of
                fence ->
                    {ok, [#{<<"sha">> := Sha, <<"state">> := <<"GRANTED">>}]} =
                        elib_pg:query(
                            <<
                                "SELECT direct_expected->>'sha256' AS sha, direct_state AS state "
                                "FROM attach_pending WHERE object_key=$1"
                            >>,
                            [Key]
                        ),
                    ?assertEqual(sha_hex(?BODY), Sha),
                    ?assertMatch({unreadable, _}, ordinary_business_read(S, Key));
                chain ->
                    Done = W2:ordinary_direct_post(
                        S, <<"finalize">>, #{object_key => Key, attempt_id => 1}
                    ),
                    ?assertNot(?F:success(Done)),
                    Checked = W2:ordinary_direct_post(S, <<"confirm">>, #{object_key => Key}),
                    ?assertNot(?F:success(Checked)),
                    ?assertMatch({unreadable, _}, ordinary_business_read(S, Key))
            end,
            Hash
        end)
    end);
expired_case(S, cs_widget, Mode) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    with_short_garage_put_url(fun() ->
        ?WH:with_widget_registration(S, garage, ?BODY, fun(_Fixture, _Cid, Key, Grant) ->
            {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
            assert_expired_put_url(Url),
            %% 真实挂钟等待至签名窗过期（2s TTL + 裕量；无假时钟）。
            timer:sleep(3100),
            ?assertEqual(400, W2:garage_put_status(Url, Headers, ?BODY)),
            emit_expired(S, Mode, 400),
            case Mode of
                fence ->
                    Status = W2:widget_direct_operation(S, Key, <<"status">>),
                    ?assert(?F:success(Status)),
                    View = ?F:payload(Status),
                    ?assertNot(is_map_key(<<"url">>, View)),
                    Asset = reserved_asset(Key),
                    assert_widget_unreadable(S, Asset);
                chain ->
                    Pending = W2:widget_confirm(S, Key, attempt_id(Grant)),
                    ?assertNot(?F:success(Pending)),
                    Asset = reserved_asset(Key),
                    assert_widget_unreadable(S, Asset)
            end
        end)
    end).

emit_expired(S, Mode, Status) ->
    io:format(user, "W403_EXPIRED_FENCE ~s~n", [
        jsone:encode(#{
            leaf => maps:get(leaf, S, <<>>),
            mode => atom_to_binary(Mode),
            expired_put_status => Status
        })
    ]).

attempt_id(Grant) ->
    #{<<"attempt_id">> := Attempt} = Grant,
    Attempt.

%% 面适配：真实签名 staging PUT → 发布链（ordinary：finalize/confirm；
%% cs_widget：proof_pending → 受限 worker → confirm → active → 经正常业务
%% 入口绑定到会话）。上下文携带后续场景复用的 key/能力/asset；measured 是
%% Wrap 包住「上传 + 发布」步骤的返回值（budget 用它把读回留在计量窗口外，
%% 同时保持在 garage registry 作用域内）。
publish(Surface, S, Bytes, Fun) ->
    publish(Surface, S, Bytes, fun(Steps) -> Steps() end, Fun).

publish(ordinary, S, Bytes, Wrap, Fun) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    W2:with_ordinary_direct_grant(S, Bytes, #{}, fun(Key, Attempt, _Hash, Url, Headers) ->
        Measured =
            Wrap(fun() ->
                ?assertEqual(200, W2:garage_put_status(Url, Headers, Bytes)),
                W2:assert_ordinary_direct_confirmation(S, Key, Attempt, Bytes)
            end),
        Fun(#{
            key => Key, url => Url, headers => Headers, asset => undefined, measured => Measured
        })
    end);
publish(cs_widget, S, Bytes, Wrap, Fun) ->
    W2 = attachment_lifecycle_v5_w601_w2_upload_tests,
    ?WH:with_widget_registration(S, garage, Bytes, fun(_Fixture, _Cid, Key, Grant) ->
        {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
        Measured =
            Wrap(fun() ->
                ?assertEqual(200, W2:garage_put_status(Url, Headers, Bytes)),
                ?WH:assert_widget_direct_confirmation(S, Key, Grant, Bytes)
            end),
        Asset = linked_asset(Key),
        %% 发布后经正常业务入口绑定到会话，访客读回才可用（见 roundtrip）。
        ?assert(?F:success(widget_send_asset(S, Asset))),
        Fun(#{
            key => Key, url => Url, headers => Headers, asset => Asset, measured => Measured
        })
    end).

%% 用户实际读回（主证据）：ordinary 走 view_url 签发后取字节；cs_widget 走
%% content 鉴权壳 302 → presigned GET。
user_read(ordinary, S, #{key := Key}, Bytes) ->
    ?assertEqual({ok, Bytes}, ordinary_business_read(S, Key));
user_read(cs_widget, S, #{asset := Asset}, Bytes) ->
    assert_widget_readable(S, Asset, Bytes).

%% 旧断言：确认后旧能力换体被拒、driver put_snapshot 调用数不变、同体重放
%% 不再产生 provider 写、回读字节不变。新证据：同 attempt 签名能力换体被
%% provider 内容契约拒绝；Direct V1 的服务端 provider 写是 copy_dispatch
%% （staging→winner），两次重放后其调用数不变；WINNER 行与用户回读不变。
confirm_old(S, Surface) ->
    Mod = attachment_storage_garage,
    meck:new(Mod, [passthrough, no_link]),
    try
        publish(Surface, S, ?BODY, fun(Ctx) ->
            #{key := Key, url := Url, headers := Headers} = Ctx,
            Before = winner_attempt_rows(Key),
            Copies = copy_calls(),
            ?assert(Copies >= 1),
            ?assertNotEqual(
                200, w2_put(Url, Headers, <<"different old capability content">>)
            ),
            ?assertEqual(Before, winner_attempt_rows(Key)),
            %% 同体重放：只读幂等或被拒，二者都不得产生第二次 provider 写。
            _ = w2_put(Url, Headers, ?BODY),
            ?assertEqual(Copies, copy_calls()),
            ?assertEqual(Before, winner_attempt_rows(Key)),
            user_read(Surface, S, Ctx, ?BODY),
            ?assertEqual({ok, ?BODY}, winner_read(Key))
        end)
    after
        meck:unload(Mod)
    end.

%% 旧断言：绕过网关的未签名直写 object 路径被 provider 拒（401/403），回读
%% 字节不变。新证据：①未签名直写 winner 路径被拒；②真实客户端的 staging
%% grant 被改指向 winner 路径（签名覆盖规范路径）被拒；已发布 winner 字节
%% 与用户回读逐字不变。
bypass_denied(S, Surface) ->
    publish(Surface, S, ?BODY, fun(Ctx) ->
        #{key := Key, url := Url, headers := Headers} = Ctx,
        [Winner] = winner_rows(Key),
        {Unsigned, Forged} = bypass_probe(Winner, Url, Headers),
        io:format("W403_PROVIDER_BYPASS ~s~n", [
            jsone:encode(#{
                leaf => maps:get(leaf, S),
                unsigned_writer => Unsigned,
                staging_grant_against_winner => Forged
            })
        ]),
        ?assert(lists:member(Unsigned, [401, 403])),
        ?assert(lists:member(Forged, [401, 403])),
        user_read(Surface, S, Ctx, ?BODY),
        ?assertEqual({ok, ?BODY}, winner_read(Key))
    end).

bypass_probe(#{<<"target_key">> := Target, <<"target_container">> := Container}, Url, Headers) ->
    Base = unicode:characters_to_binary(
        string:trim(os:getenv("W202_GARAGE_ENDPOINT"), trailing, "/")
    ),
    Raw = <<Base/binary, "/", Container/binary, "/", Target/binary>>,
    {Unsigned, _} = provider_put(Raw, [], <<"unsigned bypass writer">>),
    #{
        scheme := Scheme,
        host := Host,
        port := Port,
        path := Path,
        query := Query
    } = uri_string:parse(unicode:characters_to_binary(Url)),
    [<<>>, Bucket, _Staging | _] = binary:split(Path, <<"/">>, [global]),
    ForgedUrl =
        <<Scheme/binary, "://", Host/binary, ":", (integer_to_binary(Port))/binary, "/",
            Bucket/binary, "/", Target/binary, "?", Query/binary>>,
    {Forged, _} = provider_put(ForgedUrl, Headers, ?BODY),
    {Unsigned, Forged}.

provider_put(Url, Headers, Body) ->
    {ok, {{_, Code, _}, _, Resp}} =
        httpc:request(
            put,
            {binary_to_list(Url), Headers, "text/plain", Body},
            [{timeout, 30000}, {autoredirect, false}],
            [{body_format, binary}]
        ),
    {Code, Resp}.

%% 旧断言：支持的同一上限大小、120s 测试界内完成、回读字节一致、确认成功；
%% BEAM 二进制内存增量仅作证据（不设 SLO）。新证据：直传 staging + 服务端
%% Copy/校验在同一上限与同一 120s 界内完成；字节不经 BEAM，内存增量如实记录。
%% 计量窗口只覆盖上传与发布（对应旧叶只计量 put）；读回在窗口之外——下载
%% 缓冲属客户端进程，不计入上传/发布的内存证据。
budget(S, Surface) ->
    Size = ?F:max_bytes(Surface),
    Bytes = binary:copy(<<"a">>, Size),
    publish(
        Surface,
        S,
        Bytes,
        fun(Steps) -> with_budget(Steps) end,
        fun(#{measured := {Elapsed, Delta, _}} = Ctx) ->
            io:format(user, "W403_GATEWAY_BUDGET ~s~n", [
                jsone:encode(#{
                    leaf => maps:get(leaf, S),
                    payload_bytes => Size,
                    peak_binary_delta_bytes => Delta,
                    elapsed_ms => Elapsed,
                    throughput_bytes_per_second => (Size * 1000) div max(1, Elapsed),
                    peak_binary_delta_per_payload => Delta / Size
                })
            ]),
            ?assert(Elapsed < 120000),
            user_read(Surface, S, Ctx, Bytes),
            ?assertEqual({ok, Bytes}, winner_read(maps:get(key, Ctx)))
        end
    ).

with_budget(Fun) ->
    erlang:garbage_collect(),
    Baseline = erlang:memory(binary),
    Parent = self(),
    Ref = make_ref(),
    Sampler =
        spawn_link(fun() ->
            attachment_lifecycle_v5_w403_driver_matrix_tests:sample_memory(Parent, Ref, Baseline)
        end),
    Started = erlang:monotonic_time(millisecond),
    Result =
        try
            Fun()
        after
            Sampler ! {stop, Ref}
        end,
    Elapsed = erlang:monotonic_time(millisecond) - Started,
    Peak =
        receive
            {memory_peak, Ref, P} -> P
        after 1000 ->
            unlink(Sampler),
            exit(Sampler, kill),
            erlang:error(memory_sampler_timeout)
        end,
    {Elapsed, max(0, Peak - Baseline), Result}.

%% ===================================================================
%% copy 门与作业原语（stat_then / inflight 共用）
%% ===================================================================

%% 门挂 attachment_storage_garage:copy_dispatch（Direct V1 唯一服务端
%% provider 写）：passthrough，仅对本 attempt 的 staging→candidate 暂停；
%% 鉴权、签名、provider 响应全部保持生产代码，不伪造 copy/HEAD 结果。
with_copy_gate(Key, Fun) ->
    Mod = attachment_storage_garage,
    meck:new(Mod, [passthrough, no_link]),
    try
        {ok, [#{<<"source_key">> := Source}]} = elib_pg:query(
            <<
                "SELECT source_key FROM attach_direct_attempt WHERE object_key=$1 "
                "ORDER BY attempt_no DESC LIMIT 1"
            >>,
            [Key]
        ),
        Parent = self(),
        Gate = make_ref(),
        ok = meck:expect(Mod, copy_dispatch, fun(Ns, Container, Src, Tgt) ->
            case Src =:= Source of
                true ->
                    Pid = self(),
                    Parent ! {w403_copy_gate, Gate, Pid},
                    receive
                        {w403_copy_release, Gate} -> ok
                    after 20000 -> erlang:error(w403_copy_gate_timeout)
                    end;
                false ->
                    ok
            end,
            meck:passthrough([Ns, Container, Src, Tgt])
        end),
        Fun(Gate)
    after
        meck:unload(Mod)
    end.

%% await_gate：作业必须已停在门内（证明发布链真实到达 copy_dispatch），
%% 超时按失败处理——不把未达屏障当 PASS。
await_gate(Gate, Job) ->
    ?assert(is_process_alive(Job)),
    receive
        {w403_copy_gate, Gate, Pid} -> Pid
    after 20000 -> erlang:error(w403_copy_gate_not_reached)
    end.

start_step(Fun) ->
    Parent = self(),
    Ref = make_ref(),
    Pid = spawn_link(fun() -> Parent ! {w403_step, Ref, Fun()} end),
    {Pid, Ref}.

finish_step(Ref) ->
    receive
        {w403_step, Ref, Result} -> Result
    after 60000 -> erlang:error(w403_step_timeout)
    end.

%% widget 受限 proof：与 W2 assert_widget_direct_confirmation 同一队列协议
%% （W601_PROOF_QUEUE 目录 + .request/.exit 文件握手，真实受限 worker）。
run_widget_proof(Asset) ->
    Queue =
        case os:getenv("W601_PROOF_QUEUE") of
            false -> error(w601_proof_worker_not_configured);
            Directory -> Directory
        end,
    Job = filename:join(Queue, integer_to_list(Asset)),
    ok = file:write_file(Job ++ ".tmp", <<>>),
    ok = file:rename(Job ++ ".tmp", Job ++ ".request"),
    await_proof_exit(Job ++ ".exit", 800).

await_proof_exit(_, 0) ->
    error(widget_proof_timeout);
await_proof_exit(Exit, Retries) ->
    case file:read_file(Exit) of
        {ok, <<"0\n">>} ->
            ok;
        {ok, _} ->
            error(widget_proof_failed);
        {error, enoent} ->
            timer:sleep(100),
            await_proof_exit(Exit, Retries - 1)
    end.

assert_widget_active(Key, Asset) ->
    {ok, [#{<<"target_key">> := _, <<"status">> := <<"active">>}]} =
        elib_pg:query(
            <<
                "SELECT a.target_key, e.status::text AS status "
                "FROM attach_direct_attempt a JOIN enterprise_asset e ON e.id=$2 "
                "WHERE a.object_key=$1 AND a.attempt_state='WINNER'"
            >>,
            [Key, Asset]
        ),
    ok.

%% 短窗前置（与 W2 frozen_internal_signature_expiry 同一先例）：只把真实
%% 签名器的 TTL 参数钉到 2s，签名算法、时钟、provider 裁决全真。到期由
%% 真 Garage 回 400 InvalidRequest（Date is too old）。
with_short_garage_put_url(Fun) ->
    ok = meck:new(elib_s3_sign, [passthrough, no_link]),
    try
        ok = meck:expect(elib_s3_sign, presign_signed_url_at, fun
            (<<"PUT">> = Method, Endpoint, Bucket, Key, Headers, Now, _TTL, Config) ->
                meck:passthrough([Method, Endpoint, Bucket, Key, Headers, Now, 2, Config]);
            (Method, Endpoint, Bucket, Key, Headers, Now, TTL, Config) ->
                meck:passthrough([Method, Endpoint, Bucket, Key, Headers, Now, TTL, Config])
        end),
        Fun()
    after
        meck:unload(elib_s3_sign)
    end.

assert_expired_put_url(Url) ->
    #{query := Query} = uri_string:parse(unicode:characters_to_binary(Url)),
    ?assertEqual(
        <<"2">>, proplists:get_value(<<"X-Amz-Expires">>, uri_string:dissect_query(Query))
    ).

sha_hex(Bytes) ->
    binary:encode_hex(crypto:hash(sha256, Bytes), lowercase).

w2_put(Url, Headers, Bytes) ->
    attachment_lifecycle_v5_w601_w2_upload_tests:garage_put_status(Url, Headers, Bytes).

copy_calls() ->
    meck:num_calls(attachment_storage_garage, copy_dispatch, '_').

winner_rows(Key) ->
    {ok, Rows} = winner_attempt_rows(Key),
    ?assertMatch([_], Rows),
    Rows.

linked_asset(Key) ->
    {ok, Rows} =
        elib_pg:query(
            <<"SELECT asset_id FROM enterprise_asset_direct_link WHERE object_key=$1">>,
            [Key]
        ),
    ?assertMatch([#{<<"asset_id">> := _}], Rows),
    [#{<<"asset_id">> := Asset}] = Rows,
    Asset.
