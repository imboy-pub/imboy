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
-define(BODY, <<"w403 original registered content">>).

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
    W2:with_widget_registration(S, garage, Bytes, fun(_Fixture, _Cid, Key, Grant) ->
        ?assertEqual({ok, []}, winner_attempt_rows(Key)),
        Asset = reserved_asset(Key),
        assert_widget_unreadable(S, Asset),
        {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
        ?assertEqual(200, W2:garage_put_status(Url, Headers, Bytes)),
        #{<<"attempt_id">> := Attempt} = Grant,
        ?assertEqual(409, maps:get(status, W2:widget_confirm(S, Key, Attempt))),
        assert_widget_unreadable(S, Asset),
        W2:assert_widget_direct_confirmation(S, Key, Grant, Bytes),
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
scenario(_, _, _) ->
    not_migrated.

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
    W2:with_widget_registration(S, garage, Bytes, fun(_Fixture, _Cid, Key, Grant) ->
        {Url, Headers, _Bucket, _Staging} = W2:garage_put_grant(Grant),
        Measured =
            Wrap(fun() ->
                ?assertEqual(200, W2:garage_put_status(Url, Headers, Bytes)),
                W2:assert_widget_direct_confirmation(S, Key, Grant, Bytes)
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
            Copies = copy_calls(Mod),
            ?assert(Copies >= 1),
            ?assertNotEqual(
                200, w2_put(Url, Headers, <<"different old capability content">>)
            ),
            ?assertEqual(Before, winner_attempt_rows(Key)),
            %% 同体重放：只读幂等或被拒，二者都不得产生第二次 provider 写。
            _ = w2_put(Url, Headers, ?BODY),
            ?assertEqual(Copies, copy_calls(Mod)),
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

w2_put(Url, Headers, Bytes) ->
    attachment_lifecycle_v5_w601_w2_upload_tests:garage_put_status(Url, Headers, Bytes).

copy_calls(Mod) ->
    meck:num_calls(Mod, copy_dispatch, '_').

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
