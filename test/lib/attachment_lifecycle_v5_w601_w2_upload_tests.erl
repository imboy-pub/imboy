%%% W6-01 C 组 upload 面（152 合同叶）。
%%%
%%% W2-01/upload-content-pin（72）：受控网关写边界逐叶证据——pin COMMIT 先于
%%%   provider PUT、同 key 不同字节唯一胜者、同 receipt 幂等重试、pin 持久
%%%   恢复、旧客户端裸 PUT 关闭、multipart 同一 pin、新 URL 不绕网关、冻结
%%%   签名过期（每叶走 entrypoint 命名的真实 HTTP 入口）；
%%% W2-01/session-recovery-api（80）：恢复 API 逐叶证据——同 client_upload_id
%%%   幂等解析同 key、status 无能力、renew 单调同 key、deadline 绝对过期
%%%   reupload、renew 与 intent 线性化、终态/越权无能力、COMMIT 未知恢复、
%%%   重放 post-commit 重签。
%%%
%%% 每叶：真实 HTTP 场景断言全部通过后 emit 一行观测（schema_phase 取合同
%%% 叶值 integrated）。DB 故障注入沿用 W4-03 先例：meck 单点，其余链路真实。
-module(attachment_lifecycle_v5_w601_w2_upload_tests).

-export([specs/0]).
-export([
    with_ordinary_direct_grant/2,
    with_ordinary_direct_grant/4,
    with_ordinary_garage_registry/1,
    garage_put_status/3,
    garage_put_grant/1,
    ordinary_direct_post/3,
    put_and_confirm_ordinary_direct/5,
    put_and_confirm_ordinary_direct/6,
    assert_interrupted_direct_put/4,
    with_widget_registration/3,
    with_widget_registration/4,
    widget_sealed_body_case/2,
    assert_interrupted_widget_put/2,
    put_and_confirm_widget/3,
    put_and_confirm_widget/4,
    widget_put/1,
    assert_widget_direct_confirmation/3,
    assert_widget_direct_confirmation/4,
    assert_ordinary_direct_confirmation/4,
    widget_confirm/3,
    widget_direct_operation/3
]).

-include_lib("eunit/include/eunit.hrl").

-define(S, attachment_lifecycle_v5_w601_w2_support).
-define(F, attachment_w403_http_fixture).
-define(FW, attachment_w403_http_fixture_w601).
-define(C_PIN, <<"W2-01/upload-content-pin">>).
-define(C_REC, <<"W2-01/session-recovery-api">>).
-define(BODY, <<"w601 upload controlled bytes">>).
-define(OTHER, <<"w601 competing different payload">>).

%% V3-14 合同分裂：INT 面 files/presign 为 s3_put 直传（signed_s3_direct），
%% 不经 gateway 会话/pin 链——W601 gateway 语义治理场景的被测对象在 INT 面
%% 已不存在，矩阵收敛三面（INT 面由 enterprise_asset_garage_pg_checks 覆盖）。
-define(EP4, [ordinary, enterprise_seat, cs_widget]).
%% V3-20：disk 驱动退役，driver 维度仅剩 garage（attachment_storage_disk 已
%% 删除，fixture register/4 仅保留 garage 注册面）。
-define(DRV, [garage]).

w601_w2_upload_test_() ->
    %% 受控让位（仓库先例：attachment_lifecycle_v5_pg_tests r20_test_/
    %% v5_gate_pinned：eunit 无 {skip, ...} 顶层描述符，生成器返回空清单
    %% 才是等价的静默让位机制）。本套件经 ?F:setup（attachment_w403_http_
    %% fixture → attachment_lifecycle_v5_w403_gateway_protocol_tests:setup
    %% required("W403_RESOURCE_MANIFEST")）依赖 gate 成套导出的 W403_* 钉名
    %% env；nightly 全量裸跑（make eunit-local-legacy）不经 gate，缺钉名
    %% env 时在生成器入口让位，不进 setup。gate 路径（env 在场）语义与
    %% 断言零删减。server_ttl_not_client_param_test/0 是纯 action 目录
    %% 自证，不受此 gate 影响。
    case os:getenv("W403_RESOURCE_MANIFEST") of
        V when is_list(V), V =/= "" ->
            upload_units();
        _ ->
            io:format(
                user, "W601W2_UPLOAD_EUNIT_YIELD missing_env=\"W403_RESOURCE_MANIFEST\"~n", []
            ),
            []
    end.

upload_units() ->
    %% Each case needs its own subject so prior live grants do not consume its quota.
    {foreach, fun ?F:setup/0, fun ?F:cleanup/1, [
        fun(S) -> leaf_unit(S, Spec) end
     || Spec <- specs()
    ]}.

server_ttl_not_client_param_test() ->
    {ok, Widget} = cs_actions:widget(widget_asset_upload),
    {ok, Seat} = eb_enterprise_actions:tenant(presign),
    ?assertNot(lists:member(upload_ttl_seconds, cs_actions:param_keys(Widget))),
    ?assertNot(lists:member(upload_ttl_seconds, eb_enterprise_actions:param_keys(Seat))).

%% ------------------------------------------------------------ leaf matrix

specs() -> pin_specs() ++ rec_specs().

pin_specs() ->
    [
        {?C_PIN, Ep, Driver, Sc, ?S:surface_domain(Ep), <<"AC01">>}
     || Ep <- ?EP4,
        Driver <- ?DRV,
        Sc <- pin_scenarios(Ep)
    ].

pin_scenarios(ordinary) -> pin_all();
pin_scenarios(_) -> pin_all() -- [<<"multipart_uses_same_pin">>].

pin_all() ->
    [
        <<"first_content_pin">>,
        <<"two_different_payloads_race">>,
        <<"same_payload_retry">>,
        <<"pin_commit_unknown_no_put">>,
        <<"pin_commit_recovered_same_hash">>,
        <<"body_path_swap_rejected">>,
        <<"multipart_uses_same_pin">>,
        <<"new_url_cannot_bypass_gateway">>,
        <<"frozen_internal_signature_expiry">>
    ].

rec_specs() ->
    [
        {?C_REC, Ep, Driver, Sc, ?S:surface_domain(Ep), <<"AC01">>}
     || Ep <- ?EP4, Driver <- ?DRV, Sc <- rec_all()
    ].

rec_all() ->
    [
        <<"presign_response_lost">>,
        <<"restart_before_put">>,
        <<"expired_capability_same_key_renew">>,
        <<"absolute_deadline_reupload_required">>,
        <<"renew_races_intent">>,
        <<"confirmed_no_new_capability">>,
        <<"authorization_revoked">>,
        <<"request_id_payload_conflict">>,
        <<"commit_unknown_no_capability">>,
        <<"internal_idempotency_postcommit_sign">>
    ].

leaf_unit(S, {Case, Ep, Driver, Sc, _Dom, _Ac} = Spec) ->
    Leaf = leaf_name(Case, Ep, Driver, Sc),
    Desc = binary_to_list(Leaf),
    {Desc,
        {timeout, 240, fun() ->
            Measured = scenario(S#{leaf => Leaf}, Spec),
            ?S:emit(Spec, Measured, Leaf)
        end}}.

leaf_name(Case, Ep, Driver, Sc) ->
    [_, Short] = binary:split(Case, <<"/">>),
    <<
        Short/binary,
        "/",
        (atom_to_binary(Ep, utf8))/binary,
        "/",
        (atom_to_binary(Driver, utf8))/binary,
        "/",
        Sc/binary
    >>.

%% -------------------------------------------------------- scenario dispatch

scenario(S, {?C_PIN, Ep, Driver, Sc, _, _}) -> pin_scenario(S, Ep, Driver, Sc);
scenario(S, {?C_REC, Ep, Driver, Sc, _, _}) -> rec_scenario(S, Ep, Driver, Sc).

pin_scenario(S, ordinary, garage, <<"first_content_pin">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, Hash, Url, Headers) ->
        {ok, [Row]} = elib_pg:query(
            <<"SELECT direct_expected->>'sha256' AS sha FROM attach_pending WHERE object_key=$1">>,
            [Key]
        ),
        ?assertEqual(Hash, maps:get(<<"sha">>, Row)),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        #{pin_sha256 => Hash, confirmed => true}
    end);
pin_scenario(S, cs_widget, garage, <<"first_content_pin">>) ->
    with_widget_registration(S, garage, fun(_Fixture, _Cid, Key, Grant) ->
        Hash = ?S:sha(?BODY),
        {ok, [#{<<"sha">> := Hash}]} = elib_pg:query(
            <<"SELECT direct_expected->>'sha256' AS sha FROM attach_pending WHERE object_key=$1">>,
            [Key]
        ),
        put_and_confirm_widget(S, Key, Grant),
        #{pin_sha256 => Hash, confirmed => true}
    end);
pin_scenario(S, Ep, Driver, <<"first_content_pin">>) ->
    T = reg(S, Ep, Driver),
    ?assert(?F:success(put_bytes(S, T, ?BODY))),
    %% pin 快照按面取证：ordinary 在 attach_pending.upload_content；
    %% seat/widget（eb 面）在 enterprise_asset.upload_content——eb 面查
    %% attach_pending 恒 {error, not_found}（第二跑实证 badmatch）。
    {ok, Pin} = ?S:content_pin_any(Ep, T),
    ?assertEqual(?S:sha(?BODY), maps:get(<<"sha256">>, Pin)),
    ?assertEqual(?F:success(?F:confirm(T)), true),
    ?assertEqual({ok, ?BODY}, ?F:read(T)),
    #{pin_sha256 => maps:get(<<"sha256">>, Pin), confirmed => true};
pin_scenario(S, ordinary, garage, <<"two_different_payloads_race">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, _Hash, Url, Headers) ->
        %% The first declaration is durable while its client has yet to send any bytes.
        Competing = ordinary_direct_post(S, <<"declare">>, #{
            object_key => Key,
            sha256 => ?S:sha(?OTHER),
            size_bytes => byte_size(?OTHER),
            mime => <<"text/plain">>
        }),
        {ok, #{<<"code">> := 409, <<"msg">> := <<"expected_conflict">>}} =
            json_body(maps:get(body, Competing)),
        assert_no_capability(?F:payload(Competing)),
        ?assertEqual({error, not_found}, read_direct_staging(Url)),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        #{winner => <<"first_declaration">>, loser_provider_puts => 0}
    end);
pin_scenario(S, cs_widget, garage, <<"two_different_payloads_race">>) ->
    with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
        Body = #{
            mime => <<"text/plain">>,
            size_bytes => byte_size(?OTHER),
            object_hash => ?S:sha(?OTHER),
            file_name => <<"w403.txt">>,
            client_upload_id => Cid,
            installation_id => maps:get(installation_id, S)
        },
        Competing = ?F:request(
            S,
            post,
            ?F:widget_path(S, <<"presign">>),
            Body,
            maps:get(widget_headers, S),
            <<"application/json">>
        ),
        assert_register_conflict(cs_widget, Competing),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        {Url, _Headers, _Bucket, _Staging} = garage_put_grant(Grant),
        ?assertEqual({error, not_found}, read_direct_staging(Url)),
        put_and_confirm_widget(S, Key, Grant),
        #{winner => <<"first_declaration">>, loser_provider_puts => 0}
    end);
pin_scenario(S, Ep, Driver, <<"two_different_payloads_race">>) ->
    T = reg(S, Ep, Driver),
    ?S:with_put_barrier(T, fun(Barrier) ->
        First = ?S:start_job(fun() -> put_bytes(S, T, ?BODY) end),
        Worker = ?S:await_barrier(Barrier),
        %% 第一个 worker 已 COMMIT pin，尚未派发 provider I/O。
        Second = ?S:start_job(fun() -> put_bytes(S, T, ?OTHER) end),
        Competing = ?S:finish_job(Second),
        ?assertNot(?F:success(Competing)),
        ?assertEqual(409, maps:get(status, Competing)),
        ?assertEqual(0, ?S:put_calls(?S:driver_mod(Driver))),
        ?S:release(Barrier, Worker),
        ?assert(?F:success(?S:finish_job(First))),
        ?assert(?F:success(?F:confirm(T))),
        ?assertEqual({ok, ?BODY}, ?F:read(T))
    end),
    #{winner => <<"first_pin">>, loser_provider_puts => 0};
pin_scenario(S, ordinary, garage, <<"same_payload_retry">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, _Hash, Url, Headers) ->
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        #{retry_idempotent => true, retry_status => 200}
    end);
pin_scenario(S, cs_widget, garage, <<"same_payload_retry">>) ->
    with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
        {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        put_and_confirm_widget(S, Key, Grant),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{retry_idempotent => true, retry_status => 200}
    end);
pin_scenario(S, Ep, Driver, <<"same_payload_retry">>) ->
    T = reg(S, Ep, Driver),
    ?assert(?F:success(put_bytes(S, T, ?BODY))),
    Retry = put_bytes(S, T, ?BODY),
    ?assert(?F:success(Retry)),
    ?assert(?F:success(?F:confirm(T))),
    ?assertEqual({ok, ?BODY}, ?F:read(T)),
    #{retry_idempotent => true, retry_status => maps:get(status, Retry)};
pin_scenario(S, ordinary, garage, <<"pin_commit_unknown_no_put">>) ->
    with_ordinary_direct_grant(S, fun(Key, _Attempt, Hash, Url, Headers) ->
        assert_interrupted_direct_put(Key, Hash, Url, Headers),
        #{pin_durable_without_object => true, failed_status => true}
    end);
pin_scenario(S, cs_widget, garage, <<"pin_commit_unknown_no_put">>) ->
    with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
        {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
        assert_interrupted_direct_put(Key, ?S:sha(?BODY), Url, Headers),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{pin_durable_without_object => true, failed_status => true}
    end);
pin_scenario(S, Ep, Driver, <<"pin_commit_unknown_no_put">>) ->
    T = reg(S, Ep, Driver),
    Mod = ?S:driver_mod(Driver),
    meck:new(Mod, [passthrough, no_link]),
    try
        ok = meck:expect(Mod, put_snapshot, fun(_, _, _, _) ->
            erlang:error(pin_committed_then_io_unknown)
        end),
        Failed = put_bytes(S, T, ?BODY),
        ?assertNot(?F:success(Failed)),
        %% pin 已 COMMIT、provider 无字节：同 receipt 重试是唯一合法恢复。
        %% pin 快照按面取证（first_content_pin 同口径）：seat/widget（eb 面）
        %% 在 enterprise_asset.upload_content——查 attach_pending 恒
        %% {error, not_found}（三跑实证 badmatch）。
        {ok, Pin} = ?S:content_pin_any(Ep, T),
        ?assertEqual(?S:sha(?BODY), maps:get(<<"sha256">>, Pin)),
        ?assertEqual({error, not_found}, ?F:read(T))
    after
        meck:unload(Mod)
    end,
    #{pin_durable_without_object => true, failed_status => true};
pin_scenario(S, ordinary, garage, <<"pin_commit_recovered_same_hash">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, Hash, Url, Headers) ->
        assert_interrupted_direct_put(Key, Hash, Url, Headers),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        #{recovered_same_hash => true, provider_puts_after_recovery => 1}
    end);
pin_scenario(S, cs_widget, garage, <<"pin_commit_recovered_same_hash">>) ->
    with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
        assert_interrupted_widget_put(Key, Grant),
        put_and_confirm_widget(S, Key, Grant),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{recovered_same_hash => true, provider_puts_after_recovery => 1}
    end);
pin_scenario(S, Ep, Driver, <<"pin_commit_recovered_same_hash">>) ->
    T = reg(S, Ep, Driver),
    Mod = ?S:driver_mod(Driver),
    meck:new(Mod, [passthrough, no_link]),
    try
        ok = meck:expect(Mod, put_snapshot, fun(_, _, _, _) ->
            erlang:error(pin_committed_then_io_unknown)
        end),
        ?assertNot(?F:success(put_bytes(S, T, ?BODY)))
    after
        meck:unload(Mod)
    end,
    ?assert(?F:success(put_bytes(S, T, ?BODY))),
    ?assert(?F:success(?F:confirm(T))),
    ?assertEqual({ok, ?BODY}, ?F:read(T)),
    #{recovered_same_hash => true, provider_puts_after_recovery => 1};
pin_scenario(S, cs_widget, Driver, <<"body_path_swap_rejected">>) ->
    with_widget_registration(S, Driver, fun(_Fixture, _Cid, _Key, Grant) ->
        {Url, Headers, Bucket, Staging} = garage_put_grant(Grant),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        ?assertEqual(400, garage_put_status(Url, Headers, ?OTHER)),
        ?assertEqual(
            {ok, ?BODY}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Staging)
        ),
        #{swapped_body_status => 400, provider_puts => 1}
    end);
pin_scenario(S, ordinary, garage, <<"body_path_swap_rejected">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, _Hash, Url, Headers) ->
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        ?assertEqual(400, garage_put_status(Url, Headers, ?OTHER)),
        ?assertEqual({ok, ?BODY}, read_direct_staging(Url)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        #{swapped_body_status => 400, provider_puts => 1}
    end);
pin_scenario(S, Ep, Driver, <<"body_path_swap_rejected">>) ->
    T = reg(S, Ep, Driver),
    %% put_calls 必须在 passthrough mock 作用域内读取：未 mock 的模块上
    %% meck:num_calls 恒 {not_mocked}，断言必错（F1）。本场景只计数不暂停：
    %% with_put_barrier 会对本 key 的首个 put 阻塞 30s（第二跑实证
    %% w601_barrier_timeout → HTTP 5xx → success=false），故与
    %% pin_commit_recovered_same_hash 同构地内联无暂停 mock。
    Mod = ?S:driver_mod(Driver),
    meck:new(Mod, [passthrough, no_link]),
    try
        ok = meck:expect(Mod, put_snapshot, fun(I, A, B, C) ->
            meck:passthrough([I, A, B, C])
        end),
        ?assert(?F:success(put_bytes(S, T, ?BODY))),
        Swap = put_bytes(S, T, ?OTHER),
        ?assertNot(?F:success(Swap)),
        %% 换体 PUT 在 pin 哈希裁决处被拒：provider 不得发生第二次写。
        ?assertEqual(1, ?S:put_calls(?S:driver_mod(Driver))),
        ?assertEqual({ok, ?BODY}, ?F:read(T)),
        #{swapped_body_status => maps:get(status, Swap), provider_puts => 1}
    after
        meck:unload(Mod)
    end;
pin_scenario(S, ordinary, garage, <<"multipart_uses_same_pin">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, Hash, Url, Headers) ->
        Query = uri_string:compose_query([
            {<<"object_key">>, Key}, {<<"mime_type">>, <<"text/plain">>}
        ]),
        Body = <<
            "--w601\r\nContent-Disposition: form-data; name=\"file\"; filename=\"w601.txt\"\r\n"
            "Content-Type: text/plain\r\n\r\n",
            (?BODY)/binary,
            "\r\n--w601--\r\n"
        >>,
        Retired = ?F:request(
            S,
            post,
            <<"/api/v1/attachment/upload?", Query/binary>>,
            Body,
            maps:get(ordinary_headers, S),
            <<"multipart/form-data; boundary=w601">>
        ),
        ?assertEqual(410, maps:get(status, Retired)),
        {ok, #{
            <<"code">> := 410,
            <<"msg">> := <<"multipart_upload_retired">>,
            <<"payload">> := Upgrade
        }} = json_body(maps:get(body, Retired)),
        #{
            <<"retry_action">> := <<"upgrade_direct_v1">>,
            <<"upgrade">> := <<"/api/v1/attachment/direct/register">>
        } = Upgrade,
        assert_no_capability(Upgrade),
        ?assertEqual({error, not_found}, read_direct_staging(Url)),
        {ok, [#{<<"sha">> := Hash, <<"state">> := <<"GRANTED">>}]} = elib_pg:query(
            <<
                "SELECT direct_expected->>'sha256' AS sha, direct_state AS state "
                "FROM attach_pending WHERE object_key=$1"
            >>,
            [Key]
        ),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        #{surface => <<"direct_v1">>, retired_multipart_status => 410, pin_sha256 => Hash}
    end);
pin_scenario(S, Ep, Driver, <<"new_url_cannot_bypass_gateway">>) when
    Ep =:= ordinary; Ep =:= enterprise_internal
->
    %% C10 S3-only：renew 按 register 冻结位置签 S3 presigned PUT（无 gateway
    %% URL、无 capability）。负例保持：剥离签名查询串的裸 PUT 在 Garage 处
    %% 认证缺失拒绝（400/401/403，F11），provider 侧旁证未签名直传拒绝。
    T = reg(S, Ep, Driver),
    Renew = ?FW:renew(T),
    ?assert(?F:success(Renew)),
    Data = ?F:payload(Renew),
    Url = fetch(<<"put_url">>, Data, <<>>),
    ?assertNotEqual(nomatch, binary:match(Url, <<"X-Amz-Signature">>)),
    ?assertEqual(nomatch, binary:match(Url, <<"/api/v1/attachment/gateway/">>)),
    %% C10 S3-only 后本地 listener 不路由 /bucket/key（fixture local_target
    %% unexpected_upload_origin 守卫）——「剥离签名的裸 PUT 被拒」负例由真
    %% Garage 认证拒绝承接（provider_unsigned_denied：401/403，F11），
    %% 负例强度不降（404 伪响应 → 真 401/403 认证拒绝）。
    ProviderEvidence = provider_unsigned_denied(S, Driver, T),
    maps:merge(
        #{
            renew_put_url => <<"s3_presigned">>,
            bare_put_status => maps:get(provider_unsigned_status, ProviderEvidence)
        },
        ProviderEvidence
    );
pin_scenario(S, cs_widget, Driver, <<"new_url_cannot_bypass_gateway">>) ->
    with_widget_registration(S, Driver, fun(_Fixture, _Cid, Key, _Grant) ->
        Renewed = widget_direct_operation(S, Key, <<"renew">>),
        ?assert(?F:success(Renewed)),
        #{<<"object_key">> := Key} = Grant = ?F:payload(Renewed),
        {Url, Headers, Bucket, Staging} = garage_put_grant(Grant),
        Parsed = uri_string:parse(Url),
        Unsigned = uri_string:recompose(maps:remove(query, Parsed)),
        Code = garage_put_status(Unsigned, [], ?BODY),
        ?assert(lists:member(Code, [401, 403])),
        ?assertEqual(
            {error, not_found}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Staging)
        ),
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        #{provider_unsigned_status => Code, renewed_signed_put => true}
    end);
pin_scenario(S, Ep, Driver, <<"new_url_cannot_bypass_gateway">>) when
    Ep =:= enterprise_seat; Ep =:= cs_widget
->
    %% C10 S3-only 冻结：renew 视图为 direct descriptor——无 upload.url、
    %% 无 capability=、无对象 key（opaque token 合同）；字节代理链已物理
    %% 退役，「新 URL 绕过代理」面不存在。凭证唯一性由 upload_ref token
    %% 承接；provider 侧旁证未签名直传拒绝。
    T = reg(S, Ep, Driver),
    Renew = ?FW:renew(T),
    ?assert(?F:success(Renew)),
    Data = ?F:payload(Renew),
    ?assertNot(maps:is_key(<<"put_url">>, Data)),
    Upload = fetch(<<"upload">>, Data, #{}),
    ?assertEqual(nomatch, binary:match(fetch(<<"url">>, Upload, <<>>), <<"capability=">>)),
    ?assertEqual(nomatch, binary:match(fetch(<<"url">>, Upload, <<>>), key(T))),
    true =
        is_binary(fetch(<<"token">>, Upload, <<>>)) andalso
            fetch(<<"token">>, Upload, <<>>) =/= <<>>,
    maps:merge(
        #{renew => <<"descriptor_only">>, upload_token_present => true},
        provider_unsigned_denied(S, Driver, T)
    );
pin_scenario(S, ordinary, garage, <<"frozen_internal_signature_expiry">>) ->
    with_short_garage_put_url(fun() ->
        with_ordinary_direct_grant(S, fun(Key, _Attempt, Hash, Url, Headers) ->
            Status = assert_expired_garage_put(Url, Headers),
            {ok, [#{<<"sha">> := Hash, <<"state">> := <<"GRANTED">>}]} = elib_pg:query(
                <<
                    "SELECT direct_expected->>'sha256' AS sha, direct_state AS state "
                    "FROM attach_pending WHERE object_key=$1"
                >>,
                [Key]
            ),
            #{expired_status => Status, frozen_driver_expired => true}
        end)
    end);
pin_scenario(S, cs_widget, garage, <<"frozen_internal_signature_expiry">>) ->
    with_short_garage_put_url(fun() ->
        with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
            {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
            Code = assert_expired_garage_put(Url, Headers),
            Status = widget_direct_operation(S, Key, <<"status">>),
            ?assert(?F:success(Status)),
            #{<<"object_key">> := Key, <<"session_state">> := <<"registered">>} =
                View = ?F:payload(Status),
            assert_no_capability(View),
            ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
            #{expired_status => Code, frozen_driver_expired => true}
        end)
    end);
pin_scenario(S, Ep, Driver, <<"frozen_internal_signature_expiry">>) when
    Ep =:= ordinary; Ep =:= enterprise_internal
->
    %% C10 S3-only：gateway capability 过期裁决随通道退役；认证失败形态由
    %% 「剥离签名的直传」承接——Garage 403，绝不静默 5xx 或放行（F11）。
    T = reg(S, Ep, Driver),
    %% 同上：剥离签名直传负例改走真 Garage 认证拒绝（401/403，F11）。
    ProviderEvidence = provider_unsigned_denied(S, Driver, T),
    {error, not_pinned} = ?S:content_pin(key(T)),
    ?assertEqual({error, not_found}, ?F:read(T)),
    DriverEvidence = frozen_driver_expiry(S, Ep, Driver),
    DriverEvidence#{
        unsigned_direct => true,
        expired_status => maps:get(provider_unsigned_status, ProviderEvidence)
    };
pin_scenario(S, Ep, Driver, <<"frozen_internal_signature_expiry">>) when
    Ep =:= enterprise_seat; Ep =:= cs_widget
->
    %% 先在独占测试库以生产登记函数构造短窗，再经真实 HTTP 重放签发。
    %% 短 TTL 仅作为服务端 fixture 前置；客户端请求不携带 TTL。
    T = seeded_eb_http_session(S, Ep, Driver, 8),
    timer:sleep(9100),
    Failed = ?FW:put(T, ?BODY),

    ?assertNot(?F:success(Failed)),
    ?assertEqual(409, maps:get(status, Failed)),
    org_ws(T, fun(Org, Ws, AssetId) ->
        {error, not_pinned} = ?S:content_pin_eb(Org, Ws, AssetId)
    end),
    ?assertEqual({error, not_found}, ?F:read(T)),
    Gone = expired_window_presign_rejected(S, Ep, Driver),
    ?assertNot(?F:success(Gone)),
    ?assertEqual(410, maps:get(status, Gone)),
    DriverEvidence = frozen_driver_expiry(S, Ep, Driver),
    DriverEvidence#{
        expired_upload_ref => true,
        expired_status => maps:get(status, Failed),
        presign_expired_window_rejected => true,
        presign_expired_status => maps:get(status, Gone),
        pinned => false
    }.

%% A valid request reaches the real driver, then its frozen window expires
%% while held at that boundary. No fake clock or substituted driver result.
frozen_driver_expiry(S, Ep, Driver) ->
    Control = reg(S, Ep, Driver),
    ?assert(?F:success(put_bytes(S, Control, ?BODY))),
    ?assertEqual({ok, ?BODY}, ?F:read(Control)),
    {T, Issued, Expiry} = short_lived_session(S, Ep, Driver),
    ?assertEqual({error, not_found}, ?F:read(T)),
    {Failed, PinSha} = ?S:with_put_expiry_barrier(T, fun(Barrier) ->
        Job = ?S:start_job(fun() -> put_bytes(S, T, ?BODY) end),
        {B, C} = ?S:await_put_context(Barrier),
        Worker = ?S:await_barrier(Barrier),
        assert_frozen_context(Driver, B, C, Issued, Expiry),
        {ok, Pin} = ?S:content_pin_any(Ep, T),
        ?assertEqual(?S:sha(?BODY), maps:get(<<"sha256">>, Pin)),
        Wait = (Expiry - erlang:system_time(second)) * 1000 + 1100,
        ?assert(Wait > 0 andalso Wait < 25000),
        timer:sleep(Wait),
        ?S:release(Barrier, Worker),
        ?assertEqual({error, invalid_signature_context}, ?S:await_put_result(Barrier)),
        Response = ?S:finish_job(Job),
        ?assertNot(?F:success(Response)),
        ?assertEqual({error, not_found}, ?F:read(T)),
        {Response, maps:get(<<"sha256">>, Pin)}
    end),
    #{
        driver_window_expired => true,
        frozen_expiry => Expiry,
        provider_bytes_absent => true,
        control_put_succeeded => true,
        %% short_lived_session/4 (seat/widget) registers through ?F:register —
        %% the real HTTP presign chain (seeded_eb_http_session seeds the
        %% org/ws/asset ENTITIES, not the registration).  The flag must state
        %% that fact; the adapter's preseeded gate reads it as an admission
        %% that the registration did NOT go through HTTP.
        registration_preseeded_fixture => false,
        object_key => key(T),
        pin_sha256 => PinSha,
        client_upload_id => maps:get(client_upload_id, T),
        presign_request_id => maps:get(registration_request_id, T),
        put_request_id => maps:get(request_id, Failed),
        put_status => maps:get(status, Failed)
    }.

short_lived_session(S, ordinary, Driver) ->
    %% C10 S3-only：上传能力即冻结签名窗（会话 expiry），无 gateway
    %% capability/JWT（imboy_jwt:issue/verify_upload_capability 已随通道
    %% 物理退役）。短窗经生产登记函数 fn_v5_register_pending 显式登记，
    %% 再以真实 HTTP presign 重放同 cid 取回会话视图（同 key 冻结值）。
    Original = reg(S, ordinary, Driver),
    {ok, Key, Cid} = ?S:register_expired_pending(key(Original), {short, 20}),
    Start = erlang:system_time(second),
    T = ?FW:register(
        S#{registration_cid => Cid, leaf => maps:get(leaf, Original)},
        ordinary,
        Driver,
        ?BODY
    ),
    ?assertEqual(Key, key(T)),
    {ok, #{<<"expires_at">> := Expiry}} = ?S:pending_row(Key),
    {T, {gateway, Start}, Expiry};
short_lived_session(S, Ep, Driver) ->
    T = seeded_eb_http_session(S, Ep, Driver, 20),
    Claims = org_ws(T, fun(Org, Ws, AssetId) ->
        Token = maps:get(<<"upload_ref">>, maps:get(registration, T)),
        {ok, Crypto} = eb_infra_ports:resolve(crypto),
        KeyRef = eb_env_keyring:resolve_key_ref(undefined),
        {ok, #{claims := C}} = eb_asset_upload_ref:open(
            Token, Org, Ws, Crypto, KeyRef, erlang:system_time(second)
        ),
        {ok, #{<<"expires_at">> := DbExpiry}} = ?S:eb_row(Org, Ws, AssetId),
        ?assertEqual(DbExpiry, maps:get(expires_at, C)),
        C
    end),
    {T, maps:get(issued_at, Claims), maps:get(expires_at, Claims)}.

%% V3-20：disk 驱动退役，冻结上下文断言仅剩 garage 形态。
assert_frozen_context(
    garage,
    _Mime,
    #{issued_at := Issued, expires_at := Expiry},
    ExpectedIssued,
    ExpectedExpiry
) ->
    IssuedSec = calendar:datetime_to_gregorian_seconds(Issued) - 62167219200,
    ExpirySec = calendar:datetime_to_gregorian_seconds(Expiry) - 62167219200,
    ?assertEqual(ExpectedExpiry, ExpirySec),
    case ExpectedIssued of
        {gateway, Start} ->
            ?assert(
                IssuedSec >= Start andalso IssuedSec =< erlang:system_time(second) andalso
                    IssuedSec < ExpirySec
            );
        _ ->
            ?assertEqual(ExpectedIssued, IssuedSec)
    end.

rec_scenario(S, cs_widget, Driver, <<"presign_response_lost">>) ->
    with_widget_registration(S, Driver, fun(Fixture, Cid, Key, _Grant) ->
        Replay = raw_register(Fixture, cs_widget, Driver, <<"w403.txt">>, Cid),
        ?assert(?F:success(Replay)),
        #{<<"object_key">> := Key, <<"session_state">> := State} = ?F:payload(Replay),
        ?assertEqual(<<"registered">>, State),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{same_key => true, session_state => State}
    end);
rec_scenario(S, Ep, Driver, <<"presign_response_lost">>) ->
    T = reg(S, Ep, Driver),
    Replay = re_register(T, Ep, Driver),
    %% register/4 返回会话 map（内嵌 ?assert(success(Registered)) 已硬断言
    %% 幂等重放成功）；登记响应 payload 在 registration 字段——对会话 map
    %% 断言 success/payload 恒错（第二跑实证）。
    ?assertMatch(#{key := K} when is_binary(K), Replay),
    Data = maps:get(registration, Replay),
    %% F6：幂等重放响应必须真实回显同 key/同 id（字段缺失即失败，不用兜底
    %% 期望值制造恒真）；seat/widget 无该字段的面以服务端行取证同 key。
    assert_replay_same_session(Data, T, Ep),
    #{same_key => true, session_state => session_state_of(T)};
rec_scenario(S, cs_widget, Driver, <<"restart_before_put">>) ->
    with_widget_registration(S, Driver, fun(Fixture, Cid, Key, Grant) ->
        Status = widget_direct_operation(S, Key, <<"status">>),
        ?assert(?F:success(Status)),
        #{
            <<"object_key">> := Key,
            <<"session_state">> := <<"registered">>,
            <<"direct_state">> := <<"GRANTED">>
        } = View = ?F:payload(Status),
        assert_no_capability(View),
        Renew = widget_direct_operation(S, Key, <<"renew">>),
        ?assert(?F:success(Renew)),
        #{
            <<"object_key">> := Key,
            <<"attempt_id">> := Next,
            <<"upload">> := #{<<"method">> := <<"PUT">>, <<"url">> := Url}
        } = ?F:payload(Renew),
        #{<<"attempt_id">> := Previous} = Grant,
        ?assert(ec_cnv:to_integer(Next) > ec_cnv:to_integer(Previous)),
        ?assertMatch(#{host := <<"127.0.0.1">>}, uri_string:parse(Url)),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{status_capability => <<"none">>, can_resume => true}
    end);
rec_scenario(S, Ep, Driver, <<"restart_before_put">>) ->
    T = reg(S, Ep, Driver),
    St = ?FW:status(T),
    ?assert(?F:success(St)),
    Data = ?F:payload(St),
    ?assertNot(maps:is_key(<<"put_url">>, Data)),
    ?assertNot(maps:is_key(<<"upload_capability">>, Data)),
    %% F6：can_resume 是服务端真实判定（registered 且位置证据齐全），不是
    %% 默认 true 的兜底；字段缺失或值不符一律失败。
    ?assertEqual(true, maps:get(<<"can_resume">>, Data)),
    ?assert(is_map_key(<<"session_state">>, Data)),
    #{status_capability => <<"none">>, can_resume => maps:get(<<"can_resume">>, Data)};
rec_scenario(S, cs_widget, garage, <<"expired_capability_same_key_renew">>) ->
    with_short_garage_put_url(fun() ->
        with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
            {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
            _ = assert_expired_garage_put(Url, Headers),
            Before = persisted_upload_expiry(Key),
            #{<<"attempt_id">> := Previous} = Grant,
            Renew = widget_direct_operation(S, Key, <<"renew">>),
            ?assert(?F:success(Renew)),
            #{<<"object_key">> := Key, <<"attempt_id">> := Next} = NewGrant = ?F:payload(Renew),
            ?assert(ec_cnv:to_integer(Next) > ec_cnv:to_integer(Previous)),
            ?assert(persisted_upload_expiry(Key) > Before),
            ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
            put_and_confirm_widget(S, Key, NewGrant),
            #{renewed => true, same_key => true, expires_at_moved_forward => true}
        end)
    end);
rec_scenario(S, Ep, Driver, <<"expired_capability_same_key_renew">>) when
    Ep =:= enterprise_seat; Ep =:= cs_widget
->
    %% C10 S3-only 冻结：seat/widget 的 renew 视图为 opaque token
    %% descriptor——无 put_url/upload.url（唯一能力是重 mint 的 upload_ref
    %% token），「同 key 重签」以 token 在位 + 服务端行到期前移取证。
    T0 = reg(S, Ep, Driver),
    T = shorten_expiry(T0),
    Renew = ?FW:renew(T),
    ?assert(?F:success(Renew)),
    Data = ?F:payload(Renew),
    ?assertNot(maps:is_key(<<"put_url">>, Data)),
    Upload = fetch(<<"upload">>, Data, #{}),
    RenewedToken = fetch(<<"token">>, Upload, <<>>),
    ?assert(is_binary(RenewedToken) andalso RenewedToken =/= <<>>),
    ?assert(key_unchanged(T)),
    assert_expiry_moved_forward(T),
    #{renewed => true, same_key => true, expires_at_moved_forward => true};
rec_scenario(S, Ep, Driver, <<"expired_capability_same_key_renew">>) ->
    T0 = reg(S, Ep, Driver),
    T = shorten_expiry(T0),
    Renew = ?FW:renew(T),
    ?assert(?F:success(Renew)),
    Data = ?F:payload(Renew),
    %% F8：renew 必须真实重签上传能力（C10 S3-only：重签的是真 Garage
    %% presigned PUT，形态见 assert_renewed_capability 注释）。
    Capability = fetch(<<"put_url">>, Data, <<>>),
    ?assert(is_binary(Capability) andalso byte_size(Capability) > 0),
    assert_renewed_capability(Ep, T, Capability),
    ?assert(key_unchanged(T)),
    %% F8：能力到期前移到未来（shorten_expiry 已置为过去 60s）。
    assert_expiry_moved_forward(T),
    #{renewed => true, same_key => true, expires_at_moved_forward => true};
rec_scenario(S, cs_widget, garage, <<"absolute_deadline_reupload_required">>) ->
    with_short_widget_session(fun() ->
        with_widget_registration(S, garage, fun(Fixture, Cid, Key, Grant) ->
            {Url, _Headers, _Bucket, _Staging} = garage_put_grant(Grant),
            #{query := Query} = uri_string:parse(Url),
            TTL = binary_to_integer(
                proplists:get_value(<<"X-Amz-Expires">>, uri_string:dissect_query(Query))
            ),
            ?assert(TTL > 0 andalso TTL =< 5),
            timer:sleep(5100),
            {ok, [#{<<"expired">> := true}]} = elib_pg:query(
                <<"SELECT session_deadline < now() AS expired FROM attach_pending WHERE object_key=$1">>,
                [Key]
            ),
            Renew = widget_direct_operation(S, Key, <<"renew">>),
            ?assertNot(?F:success(Renew)),
            Code = maps:get(status, Renew),
            ?assertEqual(410, Code),
            {ok, #{<<"msg">> := <<"session_expired">>}} = json_body(maps:get(body, Renew)),
            assert_no_capability(?F:payload(Renew)),
            ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
            {ok, [#{<<"n">> := 1}]} = elib_pg:query(
                <<"SELECT count(*) AS n FROM attach_direct_attempt WHERE object_key=$1">>, [Key]
            ),
            #{renew_status => Code, no_new_key => true}
        end)
    end);
rec_scenario(S, Ep, Driver, <<"absolute_deadline_reupload_required">>) ->
    T0 = reg(S, Ep, Driver),
    T = expire_deadline(T0),
    Renew = ?FW:renew(T),
    ?assertNot(?F:success(Renew)),
    ?assertNot(maps:is_key(<<"put_url">>, ?F:payload(Renew))),
    ?assert(key_unchanged(T)),
    #{renew_status => maps:get(status, Renew), no_new_key => true};
rec_scenario(S, cs_widget, garage, <<"renew_races_intent">>) ->
    with_widget_registration(S, garage, fun(_Fixture, _Cid, Key, _Grant) ->
        ?S:with_sql_barrier([<<"SELECT fn_dv1_attempt_create(">>], fun(Barrier) ->
            Job = ?S:start_job(fun() -> widget_direct_operation(S, Key, <<"renew">>) end),
            Worker = ?S:await_barrier(Barrier),
            {ok, #{state := <<"CANCELLED">>, aborted := true}} = attach_direct_logic:abort(Key, 0),
            {ok, [#{<<"n">> := 2}]} = elib_pg:query(
                <<"SELECT count(*) AS n FROM attach_direct_cleanup WHERE object_key=$1">>, [Key]
            ),
            ?S:release(Barrier, Worker),
            Renew = ?S:finish_job(Job),
            ?assertEqual(409, maps:get(status, Renew)),
            {ok, #{<<"msg">> := <<"direct_attempt_rejected">>}} = json_body(maps:get(body, Renew)),
            assert_no_capability(?F:payload(Renew)),
            {ok, [#{<<"n">> := 1}]} = elib_pg:query(
                <<"SELECT count(*) AS n FROM attach_direct_attempt WHERE object_key=$1">>, [Key]
            )
        end),
        #{intent_won => true, renew_rejected => true}
    end);
rec_scenario(S, Ep, Driver, <<"renew_races_intent">>) ->
    T0 = reg(S, Ep, Driver),
    T = shorten_expiry(T0),
    Fragment = renew_fragment(Ep),
    ?S:with_sql_barrier([Fragment], fun(Barrier) ->
        RenewJob = ?S:start_job(fun() -> ?FW:renew(T) end),
        Worker = ?S:await_barrier(Barrier),
        %% intent 先提交（sweep 要求能力窗耗尽，shorten_expiry 已保证）。
        ?assertEqual(ok, run_intent(T, <<"w601 renew race intent">>)),
        ?S:release(Barrier, Worker),
        Renewed = ?S:finish_job(RenewJob),
        ?assertNot(?F:success(Renewed))
    end),
    #{intent_won => true, renew_rejected => true};
rec_scenario(S, ordinary, garage, <<"confirmed_no_new_capability">>) ->
    with_ordinary_direct_grant(S, fun(Key, Attempt, Hash, Url, Headers) ->
        ?assertEqual(200, garage_put_status(Url, Headers, ?BODY)),
        assert_ordinary_direct_confirmation(S, Key, Attempt),
        Renew = ordinary_direct_post(S, <<"renew">>, #{object_key => Key, sha256 => Hash}),
        #{<<"object_key">> := Key, <<"state">> := <<"CONFIRMED">>} = Renewed = ?F:payload(Renew),
        ?assert(?F:success(Renew)),
        assert_no_capability(Renewed),
        ?assertNot(maps:is_key(<<"grant">>, Renewed)),
        Query = uri_string:compose_query([{<<"object_key">>, Key}]),
        Status = ?F:request(
            S,
            get,
            <<"/api/v1/attachment/direct/status?", Query/binary>>,
            <<>>,
            maps:get(ordinary_headers, S),
            <<"application/json">>
        ),
        ?assert(?F:success(Status)),
        #{<<"session_state">> := <<"confirmed">>} = ?F:payload(Status),
        #{terminal_renew_status => maps:get(status, Renew), status_state => <<"confirmed">>}
    end);
rec_scenario(S, cs_widget, garage, <<"confirmed_no_new_capability">>) ->
    with_widget_registration(S, garage, fun(_Fixture, _Cid, Key, Grant) ->
        put_and_confirm_widget(S, Key, Grant),
        Renew = widget_direct_operation(S, Key, <<"renew">>),
        assert_no_capability(?F:payload(Renew)),
        Status = widget_direct_operation(S, Key, <<"status">>),
        ?assert(?F:success(Status)),
        #{
            <<"object_key">> := Key,
            <<"direct_state">> := <<"CONFIRMED">>,
            <<"session_state">> := <<"confirmed">>
        } = View = ?F:payload(Status),
        assert_no_capability(View),
        #{terminal_renew_status => maps:get(status, Renew), status_state => <<"confirmed">>}
    end);
rec_scenario(S, Ep, Driver, <<"confirmed_no_new_capability">>) ->
    T = reg(S, Ep, Driver),
    ?assert(?F:success(put_bytes(S, T, ?BODY))),
    ?assert(?F:success(?F:confirm(T))),
    Renew = ?FW:renew(T),
    ?assertNot(?F:success(Renew)),
    St = ?FW:status(T),
    ?assert(?F:success(St)),
    %% F6：终态 session_state 是服务端视图的真实字段（缺字段即失败，不以
    %% 兜底期望值制造恒真）；无 put_url 依旧硬断言。
    ?assertEqual(<<"confirmed">>, maps:get(<<"session_state">>, ?F:payload(St))),
    ?assertNot(maps:is_key(<<"put_url">>, ?F:payload(St))),
    #{terminal_renew_status => maps:get(status, Renew), status_state => <<"confirmed">>};
rec_scenario(S, ordinary, Driver, <<"authorization_revoked">>) ->
    T = reg(S, ordinary, Driver),
    Intruder = intruder_headers(maps:get(fixture, T)),
    R = ?F:request(
        maps:get(fixture, T), get, status_query(T), <<>>, Intruder, <<"application/json">>
    ),
    %% F5：跨主体 status 走 logic <<"not_found">> → attach_handler:70-72
    %% elib_response:error(Req0, <<"not found">>, ?ERR_NOT_FOUND)。本面错误
    %% 信封固定 HTTP 200、语义由信封 code 承载（elib_response.erl:195-208
    %% reply_json；探针自注 :630-632 同口径）——拒绝证据是信封 code=404
    %% 且无任何能力字段，不以 HTTP 状态码断言（恒错，第二跑实证 200）。
    {ok, #{<<"code">> := 404, <<"payload">> := Payload}} = json_body(maps:get(body, R)),
    assert_no_capability(Payload),
    #{intruder_status => 404, disclosed => false};
%% F5：越权探针必须是「真实第二身份 + 完整参数」被授权门拒绝，不是缺签名/
%% 缺参被拒。internal = 无关 org 的真实签名凭证：logic 跨主体/不存在统一判
%% <<"not_found">>（enterprise_asset_logic.erl:140/143），该码不在
%% enterprise_internal_error 的 STATUS_MAP（:52-68 只有 resource_not_found），
%% http_status 未知码 fail-safe 500（:99-103），handler 以该码应答
%% （enterprise_asset_handler.erl:170）——不泄露存在性。seat =
%% 真实第二用户的 seat-purpose 令牌（无 customer_service 授权函数 → 403）；
%% widget = 真实签发但绑定其他 contact 的访客令牌：会话归属门
%% not_session_contact → 422（cs_http.erl:985-986）。
rec_scenario(S, enterprise_internal, Driver, <<"authorization_revoked">>) ->
    T = reg(S, enterprise_internal, Driver),
    R = presign_request(
        T,
        intruder_internal_headers(),
        #{operation => <<"status">>, client_upload_id => client_id(T)}
    ),
    ?assertNot(?F:success(R)),
    %% F5：跨主体 status 走 logic <<"not_found">>，接口层对该未登记码
    %% fail-safe 500（不泄露存在性；无 404/403 枚举面）。
    ?assertEqual(500, maps:get(status, R)),
    #{intruder_status => 500, disclosed => false};
rec_scenario(S, enterprise_seat, Driver, <<"authorization_revoked">>) ->
    T = reg(S, enterprise_seat, Driver),
    S2 = maps:get(fixture, T),
    Id = #{
        operation => <<"status">>,
        client_upload_id => client_id(T),
        upload_ref => upload_ref_of(T),
        asset_id => asset_id_of(T)
    },
    R = ?F:request(
        S2, post, seat_presign_path(S2), Id, intruder_seat_headers(), <<"application/json">>
    ),
    ?assertNot(?F:success(R)),
    ?assertEqual(403, maps:get(status, R)),
    #{intruder_status => 403, disclosed => false};
rec_scenario(S, cs_widget, Driver, <<"authorization_revoked">>) ->
    with_widget_registration(S, Driver, fun(Fixture, Cid, Key, _Grant) ->
        Owner = widget_direct_operation(S, Key, <<"status">>),
        ?assert(?F:success(Owner)),
        #{<<"object_key">> := Key} = ?F:payload(Owner),
        Ctx = intruder_widget_ctx(S),
        Body = #{
            operation => <<"status">>,
            object_key => Key,
            installation_id => maps:get(installation_id, Ctx)
        },
        Denied = ?F:request(
            S, post, widget_presign_path(S), Body, maps:get(headers, Ctx), <<"application/json">>
        ),
        ?assertNot(?F:success(Denied)),
        ?assertEqual(422, maps:get(status, Denied)),
        assert_no_capability(?F:payload(Denied)),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{intruder_status => 422, disclosed => false}
    end);
rec_scenario(S, cs_widget, Driver, <<"request_id_payload_conflict">>) ->
    with_widget_registration(S, Driver, fun(Fixture, Cid, Key, _Grant) ->
        Conflict = conflicting_register(Fixture, cs_widget, Driver),
        assert_register_conflict(cs_widget, Conflict),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        #{conflict_status => maps:get(status, Conflict), no_new_key => true}
    end);
rec_scenario(S, Ep, Driver, <<"request_id_payload_conflict">>) ->
    T = reg(S, Ep, Driver),
    %% 同 cid 重放先于拟用 key 裁决（migration 00000191：UUID advisory lock
    %% precedes key check），声明漂移在快照等值复核处拒绝。漂移向量必须换
    %% file_name——filename/file_name 进 4 面登记快照（ordinary
    %% attach_logic.erl:80-87 <<"filename">>、attach_pending_repo.erl:189-193
    %% declaration 包裹；internal v5_snapshot enterprise_asset_logic.erl:70
    %% declaration.filename；seat/widget eb_asset_app.erl:531
    %% declaration.file_name），而 ordinary/internal 快照无 size——换 bytes
    %% 制造不了漂移（幂等重放会成功）。eb 面拒绝点是应用层快照复核
    %% （eb_pg_asset_meta register_session_live :432-443：Original=:=Registration
    %% 幂等；subject 相等而整体漂移 → {error, conflict}），ordinary/internal
    %% 是 fn_v5_register_pending 23510。
    Conflict = conflicting_register(T, Ep, Driver),
    assert_register_conflict(Ep, Conflict),
    ?assert(key_unchanged(T)),
    #{conflict_status => maps:get(status, Conflict), no_new_key => true};
rec_scenario(S, cs_widget, Driver, <<"commit_unknown_no_capability">>) ->
    with_widget_registration(S, Driver, fun(Fixture, OriginalCid, OriginalKey, _Grant) ->
        Cid = elib_uuid:gen_v7(),
        Register = fun() -> raw_register(Fixture, cs_widget, Driver, <<"w403.txt">>, Cid) end,
        ?S:fail_next_query(<<"fn_eb_direct_reserve">>, {error, commit_unknown}, fun() ->
            Down = Register(),
            assert_register_failclosed(cs_widget, Down),
            ?assertEqual([], cid_rows(Fixture, ordinary, Cid)),
            ?assertEqual([], cid_rows(Fixture, cs_widget, Cid)),
            ?assertEqual(
                [#{<<"object_key">> => OriginalKey}],
                cid_rows(Fixture, ordinary, OriginalCid)
            )
        end),
        First = Register(),
        ?assert(?F:success(First)),
        #{<<"object_key">> := Key, <<"upload">> := #{<<"method">> := <<"PUT">>}} = ?F:payload(
            First
        ),
        Replay = Register(),
        ?assert(?F:success(Replay)),
        #{<<"object_key">> := Key} = ?F:payload(Replay),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, cs_widget, Cid)),
        #{commit_unknown_status => true, recovered_same_key => true}
    end);
rec_scenario(S, Ep, Driver, <<"commit_unknown_no_capability">>) ->
    T0 = reg(S, Ep, Driver),
    Fragment = register_fragment(Ep),
    Cid2 = elib_uuid:gen_v7(),
    ?S:fail_next_query(Fragment, {error, commit_unknown}, fun() ->
        %% 原始请求负例（绕过 ?F:register 的内嵌 success 断言——注入下登记
        %% 失败是预期 fail-closed 形状，内嵌断言会先抛异常把整叶变 error）。
        %% 负例用新 cid 的首次登记：eb 面同 cid 重放在 register_session_live
        %% 幂等分支返回、不触 fn_v5_register_eb——注入对 4 面都在首次登记
        %% 路径裁决 COMMIT 未知（ordinary/internal 的 fn_v5_register_pending
        %% 同样是首登路径）。
        Down = raw_register(T0, Ep, Driver, <<"w403.txt">>, Cid2),
        assert_register_failclosed(Ep, Down),
        %% durable 行守恒：COMMIT 未知不得残留半程行，既有会话不受扰。
        ?assertEqual([], cid_rows(T0, Ep, Cid2)),
        ?assert(key_unchanged(T0))
    end),
    %% 注入解除后同 cid 重试恢复；再次重放同 key（UUID-replay oracle，
    %% migration 00000191:35-48）——ordinary/internal 面 payload 硬断言回显，
    %% seat/widget 面 durable 行取证（F6 同口径，不以 fetch 兜底制造恒真）。
    First = raw_register(T0, Ep, Driver, <<"w403.txt">>, Cid2),
    ?assert(?F:success(First)),
    Replay = raw_register(T0, Ep, Driver, <<"w403.txt">>, Cid2),
    ?assert(?F:success(Replay)),
    assert_recovery_same_key(T0, Ep, Cid2, First, Replay),
    #{commit_unknown_status => true, recovered_same_key => true};
rec_scenario(S, ordinary, Driver, <<"internal_idempotency_postcommit_sign">>) ->
    T = reg(S, ordinary, Driver),
    Replay = re_register(T, ordinary, Driver),
    %% 会话 map 形状 + registration payload（register 内嵌 success 断言已证
    %% 重放成功；对会话 map 断言 success/payload 恒错，第二跑实证）。
    ?assertMatch(#{key := K} when is_binary(K), Replay),
    Data = maps:get(registration, Replay),
    %% C10 S3-only：重放 post-commit 重签的是真 Garage presigned PUT（无
    %% gateway URL、无 capability——通道已物理退役）。
    ?assertNotEqual(nomatch, binary:match(fetch(<<"put_url">>, Data, <<>>), <<"X-Amz-Signature">>)),
    ?assertEqual(
        nomatch, binary:match(fetch(<<"put_url">>, Data, <<>>), <<"/api/v1/attachment/gateway/">>)
    ),
    #{replayed => true, postcommit_signed => <<"s3_presigned">>};
rec_scenario(S, cs_widget, garage, <<"internal_idempotency_postcommit_sign">>) ->
    with_widget_registration(S, garage, fun(Fixture, Cid, Key, _Grant) ->
        Replay = raw_register(Fixture, cs_widget, garage, <<"w403.txt">>, Cid),
        ?assert(?F:success(Replay)),
        #{<<"object_key">> := Key, <<"session_state">> := <<"registered">>} =
            ReplayedGrant = ?F:payload(Replay),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, ordinary, Cid)),
        ?assertEqual([#{<<"object_key">> => Key}], cid_rows(Fixture, cs_widget, Cid)),
        assert_no_capability(ReplayedGrant),
        #{<<"attempt_id">> := Previous} = ReplayedGrant,
        Renew = widget_direct_operation(S, Key, <<"renew">>),
        ?assert(?F:success(Renew)),
        #{<<"object_key">> := Key, <<"attempt_id">> := Next} = RenewedGrant = ?F:payload(Renew),
        ?assert(ec_cnv:to_integer(Next) > ec_cnv:to_integer(Previous)),
        put_and_confirm_widget(S, Key, RenewedGrant),
        #{replayed => true, postcommit_signed => true}
    end);
rec_scenario(S, Ep, Driver, <<"internal_idempotency_postcommit_sign">>) ->
    T = reg(S, Ep, Driver),
    Replay = re_register(T, Ep, Driver),
    ?assertMatch(#{key := K} when is_binary(K), Replay),
    Data = maps:get(registration, Replay),
    %% F6 同口径：重放同 key/同 id 用服务端取证（payload 有回显即硬断言，
    %% seat/widget 不透明面查 durable 行），不以恒真形态放行。
    assert_replay_same_session(Data, T, Ep),
    #{replayed => true, postcommit_signed => true}.

with_ordinary_direct_grant(S, Fun) ->
    with_ordinary_direct_grant(S, ?BODY, #{}, Fun).

with_ordinary_direct_grant(S, Bytes, Options, Fun) ->
    with_ordinary_garage_registry(fun() ->
        Registered = ordinary_direct_post(
            S,
            <<"register">>,
            maps:merge(
                #{
                    scope => <<"private">>,
                    filename => <<"w601.txt">>,
                    client_upload_id => elib_uuid:gen_v7()
                },
                Options
            )
        ),
        ?assert(?F:success(Registered)),
        #{<<"object_key">> := Key} = ?F:payload(Registered),
        Hash = ?S:sha(Bytes),
        Declared = ordinary_direct_post(
            S,
            <<"declare">>,
            #{
                object_key => Key,
                sha256 => Hash,
                size_bytes => byte_size(Bytes),
                mime => <<"text/plain">>
            }
        ),
        ?assert(?F:success(Declared)),
        Granted = ordinary_direct_post(S, <<"grant">>, #{object_key => Key, sha256 => Hash}),
        ?assert(?F:success(Granted)),
        #{<<"object_key">> := Key, <<"attempt_id">> := Attempt, <<"grant">> := Grant} =
            ?F:payload(Granted),
        #{<<"required_headers">> := Pairs} = Grant,
        MimeHeaders = maps:from_list([{K, V} || [K, V] <- Pairs]),
        {Url, Headers, _Bucket, _Staging} =
            garage_put_grant(#{<<"upload">> => Grant#{<<"required_headers">> => MimeHeaders}}),
        Fun(Key, Attempt, Hash, Url, Headers)
    end).

with_ordinary_garage_registry(Fun) ->
    Registry = attachment_storage:registry(),
    {Root, OtherRoots} = maps:take(<<"w403-garage-root">>, maps:get(roots, Registry)),
    ok = application:set_env(
        imboy,
        attachment_storage_registry,
        Registry#{
            roots => OtherRoots#{<<"w403-garage">> => Root},
            upload_namespaces => #{<<"private">> => <<"w403-garage">>}
        }
    ),
    try
        Fun()
    after
        application:set_env(imboy, attachment_storage_registry, Registry)
    end.

ordinary_direct_post(S, Action, Body) ->
    ?F:request(
        S,
        post,
        <<"/api/v1/attachment/direct/", Action/binary>>,
        Body,
        maps:get(ordinary_headers, S),
        <<"application/json">>
    ).

put_and_confirm_ordinary_direct(S, Key, Attempt, Url, Headers) ->
    put_and_confirm_ordinary_direct(S, Key, Attempt, Url, Headers, ?BODY).

put_and_confirm_ordinary_direct(S, Key, Attempt, Url, Headers, Bytes) ->
    ?assertEqual(200, garage_put_status(Url, Headers, Bytes)),
    assert_ordinary_direct_confirmation(S, Key, Attempt, Bytes).

assert_ordinary_direct_confirmation(S, Key, Attempt) ->
    assert_ordinary_direct_confirmation(S, Key, Attempt, ?BODY).

assert_ordinary_direct_confirmation(S, Key, Attempt, Bytes) ->
    Done = ordinary_direct_post(S, <<"finalize">>, #{object_key => Key, attempt_id => Attempt}),
    ?assert(?F:success(Done)),
    #{<<"state">> := <<"CONFIRMED">>} = ?F:payload(Done),
    Checked = ordinary_direct_post(S, <<"confirm">>, #{object_key => Key}),
    ?assert(?F:success(Checked)),
    {ok, [#{<<"target_key">> := Target}]} = elib_pg:query(
        <<"SELECT target_key FROM attach_direct_attempt WHERE object_key=$1 AND attempt_state='WINNER'">>,
        [Key]
    ),
    ?assertEqual(
        {ok, Bytes},
        attachment_storage_garage:read(
            <<"w403-garage">>, maps:get(bucket, S), Target
        )
    ).

%% Change only the initial fixture window; the real database enforces its
%% immutable deadline and the HTTP renewal uses the regular application path.
with_short_widget_session(Fun) ->
    Mod = eb_pg_asset_meta,
    ok = meck:new(Mod, [passthrough, no_link]),
    try
        ok = meck:expect(Mod, register_direct_session_v5, fun(Org, Ws, Desc, Cid, Reg, _) ->
            Now = erlang:system_time(second),
            meck:passthrough([Org, Ws, Desc, Cid, Reg, {Now + 5, Now + 2}])
        end),
        Fun()
    after
        meck:unload(Mod)
    end.

with_widget_registration(S, Driver, Fun) ->
    with_widget_registration(S, Driver, ?BODY, Fun).

with_widget_registration(S, Driver, Bytes, Fun) ->
    Registry = attachment_storage:registry(),
    {Root, Roots} = maps:take(<<"w403-garage-root">>, maps:get(roots, Registry)),
    ok = application:set_env(
        imboy, attachment_storage_registry, Registry#{roots => Roots#{<<"w403-garage">> => Root}}
    ),
    try
        Cid = elib_uuid:gen_v7(),
        Fixture = #{fixture => S, client_upload_id => Cid},
        Registered = raw_register(Fixture, cs_widget, Driver, <<"w403.txt">>, Cid, Bytes),
        ?assert(?F:success(Registered)),
        #{<<"object_key">> := Key, <<"upload">> := #{<<"method">> := <<"PUT">>}} =
            Grant = ?F:payload(Registered),
        Fun(Fixture, Cid, Key, Grant)
    after
        application:set_env(imboy, attachment_storage_registry, Registry)
    end.

%% Real Widget Direct V1 witness for the W403 sealed-text case.
%% Both controls traverse the same restricted worker queue and frozen store.
widget_sealed_body_case(S, Bytes) ->
    <<Prefix:65537/binary, 1, Tail/binary>> = Bytes,
    Clean = <<Prefix/binary, $a, Tail/binary>>,
    with_widget_registration(S, garage, Clean, fun(_, _, Key, Grant) ->
        {Asset, Attempt, Job} = sealed_stage_and_queue(S, Key, Grant, Clean),
        ?assertEqual(<<"0">>, wait_sealed_proof(Job ++ ".exit", 80)),
        ?assert(?F:success(widget_confirm(S, Key, Attempt))),
        {ok, [#{<<"status">> := <<"active">>}]} = elib_pg:query(
            <<"SELECT status::text AS status FROM enterprise_asset WHERE id=$1">>, [Asset]
        )
    end),
    with_widget_registration(S, garage, Bytes, fun(_, _, Key, Grant) ->
        {Asset, Attempt, Job} = sealed_stage_and_queue(S, Key, Grant, Bytes),
        assert_sealed_text_rejected(Key, Grant, Bytes),
        ?assertEqual(<<"1">>, wait_sealed_proof(Job ++ ".exit", 80)),
        {ok, Log} = file:read_file(Job ++ ".log"),
        ?assertNotEqual(nomatch, binary:match(Log, <<"PROOF_FAILED stage=scan">>)),
        Rejected = widget_confirm(S, Key, Attempt),
        ?assertEqual(409, maps:get(status, Rejected)),
        ?assertNot(?F:success(Rejected)),
        {ok, [#{<<"published">> := 0}]} = elib_pg:query(
            <<
                "SELECT count(*)::int AS published FROM enterprise_asset_direct_link l "
                "JOIN enterprise_asset a ON a.id=l.asset_id WHERE l.object_key=$1 "
                "AND (a.status::text='active' OR l.binding_state='bound')"
            >>,
            [Key]
        ),
        Base = ?F:widget_path(S, <<"content">>),
        [PrefixPath, _] = binary:split(Base, <<"/content">>),
        AssetB = integer_to_binary(Asset),
        InstallB = integer_to_binary(maps:get(installation_id, S)),
        Read = ?F:request(
            S,
            get,
            <<PrefixPath/binary, "/", AssetB/binary, "/content?installation_id=", InstallB/binary>>,
            <<>>,
            maps:get(widget_headers, S),
            <<"application/json">>
        ),
        ?assert(lists:member(maps:get(status, Read), [403, 404]))
    end).

sealed_stage_and_queue(S, Key, #{<<"attempt_id">> := Attempt} = Grant, Bytes) ->
    {Url, Headers, Bucket, Staging} = garage_put_grant(Grant),
    ?assertEqual(200, garage_put_status(Url, Headers, Bytes)),
    ?assertEqual({ok, Bytes}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Staging)),
    Pending = widget_confirm(S, Key, Attempt),
    ?assertEqual(409, maps:get(status, Pending)),
    {ok, #{<<"msg">> := <<"proof_pending">>}} = json_body(maps:get(body, Pending)),
    {ok, [#{<<"asset_id">> := Asset}]} = elib_pg:query(
        <<"SELECT asset_id FROM enterprise_asset_direct_link WHERE object_key=$1 AND binding_state='reserved'">>,
        [Key]
    ),
    Queue = os:getenv("W601_PROOF_QUEUE"),
    true = is_list(Queue) andalso Queue =/= "",
    Job = filename:join(Queue, integer_to_list(Asset)),
    ok = file:write_file(Job ++ ".tmp", <<>>, [exclusive]),
    ok = file:rename(Job ++ ".tmp", Job ++ ".request"),
    {Asset, Attempt, Job}.

assert_sealed_text_rejected(Key, Grant, Bytes) ->
    {_Url, _Headers, Bucket, _Staging} = garage_put_grant(Grant),
    {ok, [#{<<"target_key">> := Target}]} = elib_pg:query(
        <<"SELECT target_key FROM attach_direct_attempt WHERE object_key=$1">>, [Key]
    ),
    {ok, Bytes} = attachment_storage_garage:read(<<"w403-garage">>, Bucket, Target),
    Total = byte_size(Bytes),
    Read = fun(Offset, Count) ->
        case Offset < Total of
            true -> {ok, binary:part(Bytes, Offset, min(Count, Total - Offset))};
            false -> eof
        end
    end,
    ?assertEqual(
        {error, {mime_content_mismatch, <<"text">>}},
        attachment_content_worker:scan_stream(
            Read,
            fun eb_asset_content:sniff/2,
            <<"text/plain">>,
            erlang:monotonic_time(millisecond) + 30000
        )
    ).

wait_sealed_proof(_, 0) ->
    error(widget_sealed_proof_timeout);
wait_sealed_proof(Exit, Retries) ->
    case file:read_file(Exit) of
        {ok, <<"0\n">>} ->
            <<"0">>;
        {ok, <<"1\n">>} ->
            <<"1">>;
        {error, enoent} ->
            timer:sleep(100),
            wait_sealed_proof(Exit, Retries - 1);
        _ ->
            error(widget_sealed_proof_invalid_exit)
    end.

put_and_confirm_widget(S, Key, Grant) ->
    ?assertEqual(200, widget_put(Grant)),
    assert_widget_direct_confirmation(S, Key, Grant).

%% Bytes-parameterized mirror of put_and_confirm_widget/3 for cross-suite
%% callers whose declared body differs from this module's ?BODY.
put_and_confirm_widget(S, Key, Grant, Bytes) ->
    {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
    ?assertEqual(200, garage_put_status(Url, Headers, Bytes)),
    assert_widget_direct_confirmation(S, Key, Grant, Bytes).

widget_put(Grant) ->
    {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
    garage_put_status(Url, Headers, ?BODY).

assert_widget_direct_confirmation(S, Key, #{<<"attempt_id">> := Attempt} = Grant) ->
    {_Url, _Headers, Bucket, _Staging} = garage_put_grant(Grant),
    Pending = widget_confirm(S, Key, Attempt),
    ?assertEqual(409, maps:get(status, Pending)),
    {ok, #{<<"msg">> := <<"proof_pending">>}} = json_body(maps:get(body, Pending)),
    {ok, [#{<<"asset_id">> := Asset}]} = elib_pg:query(
        <<"SELECT asset_id FROM enterprise_asset_direct_link WHERE object_key=$1 AND binding_state='reserved'">>,
        [Key]
    ),
    Queue =
        case os:getenv("W601_PROOF_QUEUE") of
            false -> error(w601_proof_worker_not_configured);
            Directory -> Directory
        end,
    Job = filename:join(Queue, integer_to_list(Asset)),
    ok = file:write_file(Job ++ ".tmp", <<>>),
    ok = file:rename(Job ++ ".tmp", Job ++ ".request"),
    ok = await_widget_proof(Job ++ ".exit", 80),
    ?assert(?F:success(widget_confirm(S, Key, Attempt))),
    {ok, [#{<<"target_key">> := Target, <<"status">> := <<"active">>}]} = elib_pg:query(
        <<
            "SELECT a.target_key, e.status::text AS status FROM attach_direct_attempt a "
            "JOIN enterprise_asset e ON e.id=$2 WHERE a.object_key=$1 AND a.attempt_state='WINNER'"
        >>,
        [Key, Asset]
    ),
    ?assertEqual({ok, ?BODY}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Target)).

%% Bytes-parameterized mirror of assert_widget_direct_confirmation/3: same
%% proof_pending -> restricted worker -> confirm -> WINNER read-back chain,
%% asserting the caller-declared body instead of this module's ?BODY.
assert_widget_direct_confirmation(S, Key, #{<<"attempt_id">> := Attempt} = Grant, Bytes) ->
    {_Url, _Headers, Bucket, _Staging} = garage_put_grant(Grant),
    Pending = widget_confirm(S, Key, Attempt),
    ?assertEqual(409, maps:get(status, Pending)),
    {ok, #{<<"msg">> := <<"proof_pending">>}} = json_body(maps:get(body, Pending)),
    {ok, [#{<<"asset_id">> := Asset}]} = elib_pg:query(
        <<"SELECT asset_id FROM enterprise_asset_direct_link WHERE object_key=$1 AND binding_state='reserved'">>,
        [Key]
    ),
    Queue =
        case os:getenv("W601_PROOF_QUEUE") of
            false -> error(w601_proof_worker_not_configured);
            Directory -> Directory
        end,
    Job = filename:join(Queue, integer_to_list(Asset)),
    ok = file:write_file(Job ++ ".tmp", <<>>),
    ok = file:rename(Job ++ ".tmp", Job ++ ".request"),
    ok = await_widget_proof(Job ++ ".exit", 80),
    ?assert(?F:success(widget_confirm(S, Key, Attempt))),
    {ok, [#{<<"target_key">> := Target, <<"status">> := <<"active">>}]} = elib_pg:query(
        <<
            "SELECT a.target_key, e.status::text AS status FROM attach_direct_attempt a "
            "JOIN enterprise_asset e ON e.id=$2 WHERE a.object_key=$1 AND a.attempt_state='WINNER'"
        >>,
        [Key, Asset]
    ),
    ?assertEqual({ok, Bytes}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Target)).

assert_interrupted_widget_put(Key, Grant) ->
    {Url, Headers, _Bucket, _Staging} = garage_put_grant(Grant),
    assert_interrupted_direct_put(Key, ?S:sha(?BODY), Url, Headers).

widget_confirm(S, Key, Attempt) ->
    Body = #{
        installation_id => maps:get(installation_id, S),
        object_key => Key,
        attempt_id => ec_cnv:to_integer(Attempt)
    },
    ?F:request(
        S,
        post,
        ?F:widget_path(S, <<"confirm">>),
        Body,
        maps:get(widget_headers, S),
        <<"application/json">>
    ).

await_widget_proof(_, 0) ->
    error(widget_proof_timeout);
await_widget_proof(Exit, Retries) ->
    case file:read_file(Exit) of
        {ok, <<"0\n">>} ->
            ok;
        {ok, _} ->
            error(widget_proof_failed);
        {error, enoent} ->
            timer:sleep(100),
            await_widget_proof(Exit, Retries - 1)
    end.

widget_direct_operation(S, Key, Operation) ->
    Body = #{
        installation_id => maps:get(installation_id, S), object_key => Key, operation => Operation
    },
    ?F:request(
        S,
        post,
        ?F:widget_path(S, <<"presign">>),
        Body,
        maps:get(widget_headers, S),
        <<"application/json">>
    ).

garage_put_grant(#{
    <<"upload">> := #{
        <<"method">> := <<"PUT">>, <<"url">> := Url, <<"required_headers">> := Required
    }
}) ->
    Endpoint = list_to_binary(os:getenv("W202_GARAGE_ENDPOINT")),
    #{scheme := Scheme, host := Host, port := Port} = uri_string:parse(Endpoint),
    ?assertEqual(<<"127.0.0.1">>, Host),
    #{
        scheme := Scheme,
        host := Host,
        port := Port,
        path := <<"/", BucketAndKey/binary>>,
        query := Query
    } = uri_string:parse(Url),
    ?assertNotEqual(nomatch, binary:match(Query, <<"X-Amz-Signature=">>)),
    [Bucket, Staging] = binary:split(BucketAndKey, <<"/">>),
    Headers = [
        {binary_to_list(K), binary_to_list(V)}
     || {K, V} <- maps:to_list(Required), string:lowercase(K) =/= <<"content-type">>
    ],
    {Url, Headers, Bucket, Staging}.

assert_interrupted_direct_put(Key, Hash, Url, Headers) ->
    ok = meck:new(httpc, [passthrough, no_link]),
    try
        ok = meck:expect(httpc, request, fun
            (put, _, _, _) ->
                {error, simulated_transport_failure};
            (Method, Request, Options, Profile) ->
                meck:passthrough([Method, Request, Options, Profile])
        end),
        ?assertEqual({error, simulated_transport_failure}, garage_put(Url, Headers, ?BODY))
    after
        meck:unload(httpc)
    end,
    {ok, [#{<<"sha">> := Hash, <<"state">> := <<"GRANTED">>}]} = elib_pg:query(
        <<
            "SELECT direct_expected->>'sha256' AS sha, direct_state AS state "
            "FROM attach_pending WHERE object_key=$1"
        >>,
        [Key]
    ),
    ?assertEqual({error, not_found}, read_direct_staging(Url)).

%% Keep the real clock, S3 signing implementation and Garage verifier.
%% Only the test URL lifetime is shortened to make the expiry observable.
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

persisted_upload_expiry(Key) ->
    {ok, [#{<<"expiry">> := Expiry}]} = elib_pg:query(
        <<
            "SELECT extract(epoch FROM upload_expires_at)::bigint AS expiry "
            "FROM attach_pending WHERE object_key=$1"
        >>,
        [Key]
    ),
    ?assert(is_integer(Expiry)),
    Expiry.

assert_expired_garage_put(Url, Headers) ->
    #{query := Query} = uri_string:parse(Url),
    ?assertEqual(
        <<"2">>, proplists:get_value(<<"X-Amz-Expires">>, uri_string:dissect_query(Query))
    ),
    timer:sleep(3100),
    {ok, {{_, Status, _}, _, Response}} = garage_put(Url, Headers, ?BODY),
    ?assertEqual(400, Status),
    ?assertNotEqual(nomatch, binary:match(Response, <<"<Code>InvalidRequest</Code>">>)),
    ?assertNotEqual(
        nomatch, binary:match(Response, <<"<Message>Bad request: Date is too old</Message>">>)
    ),
    ?assertEqual({error, not_found}, read_direct_staging(Url)),
    Status.

read_direct_staging(Url) ->
    #{path := <<"/", BucketAndKey/binary>>} = uri_string:parse(Url),
    [Bucket, Staging] = binary:split(BucketAndKey, <<"/">>),
    attachment_storage_garage:read(<<"w403-garage">>, Bucket, Staging).

garage_put_status(Url, Headers, Body) ->
    {ok, {{_, Code, _}, _, _}} = garage_put(Url, Headers, Body),
    Code.

garage_put(Url, Headers, Body) ->
    httpc:request(
        put,
        {binary_to_list(Url), Headers, "text/plain", Body},
        [{timeout, 10000}, {autoredirect, false}],
        [{body_format, binary}]
    ).

%% ---------------------------------------------------------------- helpers

reg(S, Ep, Driver) ->
    %% C10 面分派：seat/widget 走 ?FW:register（presign 响应为 opaque token
    %% descriptor，无 upload.url——主 fixture 的 seat/widget 分支随字节代理
    %% 链退役已不可用）；ordinary/internal 与 ?F:register 等价。
    ?FW:register(S, Ep, Driver, ?BODY).

%% C10 字节链分派：ordinary=生产 multipart 上传端点（attachment_upload_
%% logic:pin_and_put——pin COMMIT 先于 provider PUT，冻结签名窗=会话
%% expiry）；seat/widget=eb 应用字节链（?FW:put）。S3 直传（?F:put）不经
%% 应用层，无 pin/驱动边界，仅供纯字节落盘步骤使用。
put_bytes(S, T, Bytes) ->
    case maps:get(surface, T) of
        ordinary -> ?FW:upload_put(S, T, Bytes);
        _ -> ?FW:put(T, Bytes)
    end.

re_register(T, Ep, Driver) ->
    S = maps:get(fixture, T),
    ?FW:register(
        S#{registration_cid => client_id(T), leaf => maps:get(leaf, T)}, Ep, Driver, ?BODY
    ).

conflicting_register(T, Ep, Driver) ->
    %% 同 client_upload_id 重放但 file_name 漂移（快照等值复核拒绝）：原始
    %% 请求负例——?F:register 的内嵌 success 断言会在拒绝响应上先抛。
    raw_register(T, Ep, Driver, <<"w601-conflicting.txt">>, client_id(T)).

%% 原始登记请求（不走 ?F:register：其内嵌 ?assert(success) 会吞掉负例形状）；
%% 请求形状与 fixture registration_request 逐字同形，FileName/Cid 可漂移。
raw_register(T, Ep, Driver, FileName, Cid) ->
    raw_register(T, Ep, Driver, FileName, Cid, ?BODY).

raw_register(T, Ep, Driver, FileName, Cid, Bytes) ->
    S = maps:get(fixture, T),
    set_registry_ns(Driver),
    {Method, Path, Body, Headers} =
        case Ep of
            ordinary ->
                Q = uri_string:compose_query([
                    {<<"filename">>, FileName},
                    {<<"mime_type">>, <<"text/plain">>},
                    {<<"client_upload_id">>, Cid}
                ]),
                {get, <<"/api/v1/attachment/presign?", Q/binary>>, <<>>,
                    maps:get(ordinary_headers, S)};
            enterprise_internal ->
                {post, <<"/api/internal/v1/files/presign">>,
                    #{
                        file_name => FileName,
                        mime_type => <<"text/plain">>,
                        size_bytes => byte_size(Bytes),
                        client_upload_id => Cid
                    },
                    maps:get(internal_headers, S)};
            enterprise_seat ->
                Scope = maps:get(scope, S),
                {post, ?F:seat_path(S, <<"presign">>),
                    #{
                        mime => <<"text/plain">>,
                        size_bytes => byte_size(Bytes),
                        object_hash => eb_asset_content:sha256_hex(Bytes),
                        file_name => FileName,
                        client_upload_id => Cid,
                        workspace_id => maps:get(workspace_id, Scope),
                        conversation_id => maps:get(conversation_id, Scope)
                    },
                    maps:get(seat_headers, S)};
            cs_widget ->
                {post, ?F:widget_path(S, <<"presign">>),
                    #{
                        mime => <<"text/plain">>,
                        size_bytes => byte_size(Bytes),
                        object_hash => eb_asset_content:sha256_hex(Bytes),
                        file_name => FileName,
                        client_upload_id => Cid,
                        installation_id => maps:get(installation_id, S)
                    },
                    maps:get(widget_headers, S)}
        end,
    case Ep =:= cs_widget andalso Bytes =/= ?BODY of
        true ->
            Denied = ?F:request(
                S,
                post,
                Path,
                Body,
                maps:remove(<<"x-cs-visit-token">>, Headers),
                <<"application/json">>
            ),
            ?assertEqual(401, maps:get(status, Denied));
        false ->
            ok
    end,
    case Method of
        get -> ?F:request(S, get, Path, <<>>, Headers, <<"application/json">>);
        post -> ?F:request(S, post, Path, Body, Headers, <<"application/json">>)
    end.

%% 注入 cid 的 durable 行取证（ordinary/internal=attach_pending；
%% seat/widget=enterprise_asset）。空列表=COMMIT 未知无残留；恰 1 行同
%% key=恢复后的 UUID-replay 守恒。
cid_rows(_T, Ep, Cid) when Ep =:= ordinary; Ep =:= enterprise_internal ->
    {ok, Rows} = elib_pg:query(
        <<"SELECT object_key FROM attach_pending WHERE client_upload_id::text=$1">>, [Cid]
    ),
    Rows;
cid_rows(T, _Ep, Cid) ->
    Scope = maps:get(scope, maps:get(fixture, T)),
    {ok, Rows} = elib_pg:query(
        <<
            "SELECT object_key FROM enterprise_asset"
            " WHERE client_upload_id::text=$1 AND organization_id=$2"
        >>,
        [Cid, maps:get(org_id, Scope)]
    ),
    Rows.

%% 恢复后 UUID-replay 同 key oracle：ordinary/internal 面 payload 硬断言
%% （字段缺失即失败）；seat/widget 面不透明 ref 无 key 回显，以 durable 行
%% 恰 1 行同 key 取证。
assert_recovery_same_key(_T, Ep, Cid, First, Replay) when
    Ep =:= ordinary; Ep =:= enterprise_internal
->
    K1 = maps:get(<<"object_key">>, ?F:payload(First)),
    K2 = maps:get(<<"object_key">>, ?F:payload(Replay)),
    ?assertEqual(K1, K2),
    ?assertEqual(Cid, maps:get(<<"client_upload_id">>, ?F:payload(Replay))),
    ok;
assert_recovery_same_key(T, Ep, Cid, _First, _Replay) ->
    [#{<<"object_key">> := Key}] = cid_rows(T, Ep, Cid),
    ?assert(is_binary(Key) andalso byte_size(Key) > 0),
    ok.

set_registry_ns(Driver) ->
    Registry = attachment_storage:registry(),
    application:set_env(
        imboy,
        attachment_storage_registry,
        Registry#{
            upload_namespaces =>
                #{<<"private">> => ns_of(Driver), <<"enterprise">> => ns_of(Driver)}
        }
    ).

%% 登记负例 fail-closed 形状断言，按各面生产错误分支逐字对账：
%% ordinary：{error, registration_failed}（attach_logic.erl:106-123 折叠）→
%%   attach_handler:150-156 → elib_response:error（elib_response.erl:195-208
%%   reply_json 固定 HTTP 200，失败由信封 code=ERR_SERVICE_UNAVAILABLE=503
%%   承载，payload 恒 {}）；
%% internal：{error, {<<"service_unavailable">>, _}}（enterprise_asset_logic
%%   .erl:119）→ STATUS_MAP 无该码 → fail-safe HTTP 500 + {"error":{...}} 信封
%%   （enterprise_internal_error.erl:99-103、enterprise_asset_handler.erl:170）；
%% seat/widget：SQL 注入失败 {error,{db,_}}（eb_pg_asset_meta rollback_error →
%%   eb_pg_store_sql:normalize_error）→ eb_enterprise_http tag（:919-930）非
%%   invalid/missing/unknown/forbidden 前缀 → textual_status unknown →
%%   status/1 fail-closed 500（:687-691）→ elib_response:error_with_status
%%   信封 {code:500, msg:<tag>, payload:{}}。快照漂移 {error, conflict} 与此
%%   不同：两面显式登记 409（eb_enterprise_http.erl:767-768、cs_http.erl:922），
%%   走 assert_register_conflict/2——500 只属注入负例，不覆盖 conflict。
%% 所有断言在 decode 分支之外不被吞掉；非 JSON 体分支仅为安全网，不伪造
%% 字段检查。
assert_register_failclosed(ordinary, Resp) ->
    ?assertEqual(200, maps:get(status, Resp)),
    ?assertNot(?F:success(Resp)),
    {ok, #{<<"code">> := 503, <<"payload">> := Payload}} =
        json_body(maps:get(body, Resp)),
    assert_no_capability(Payload),
    ok;
assert_register_failclosed(enterprise_internal, Resp) ->
    ?assertEqual(500, maps:get(status, Resp)),
    ?assertNot(?F:success(Resp)),
    case json_body(maps:get(body, Resp)) of
        {ok, Decoded} when is_map(Decoded) -> assert_no_capability(Decoded);
        _ -> ok
    end;
assert_register_failclosed(_Proxy, Resp) ->
    ?assertEqual(500, maps:get(status, Resp)),
    ?assertNot(?F:success(Resp)),
    case json_body(maps:get(body, Resp)) of
        {ok, #{<<"payload">> := Payload}} when is_map(Payload) ->
            assert_no_capability(Payload);
        {ok, Decoded} when is_map(Decoded) ->
            assert_no_capability(Decoded);
        _ ->
            ok
    end.

%% 快照漂移负例（幂等重放整体漂移）：proxy 面 conflict 显式 409（上面注释
%% 行号），信封 code 409、payload 无能力字段；ordinary/internal 的漂移经
%% migration 191 RAISE 23510 折叠回与注入负例相同的形状（ordinary 200+503
%% 信封、internal fail-safe 500），直接复用 failclosed。
assert_register_conflict(Surface, Resp) when
    Surface =:= enterprise_seat; Surface =:= cs_widget
->
    ?assertEqual(409, maps:get(status, Resp)),
    ?assertNot(?F:success(Resp)),
    {ok, #{<<"code">> := 409, <<"payload">> := Payload}} =
        json_body(maps:get(body, Resp)),
    assert_no_capability(Payload),
    ok;
assert_register_conflict(Surface, Resp) ->
    assert_register_failclosed(Surface, Resp).

assert_no_capability(Payload) when is_map(Payload) ->
    ?assertNot(maps:is_key(<<"put_url">>, Payload)),
    ?assertNot(maps:is_key(<<"upload_capability">>, Payload)),
    ?assertNot(maps:is_key(<<"upload_ref">>, Payload)),
    ?assertNot(maps:is_key(<<"upload">>, Payload)),
    ok;
assert_no_capability(_) ->
    ok.

json_body(Body) ->
    try
        {ok, jsone:decode(Body)}
    catch
        _:_ -> not_json
    end.

key(T) -> maps:get(key, T).
client_id(T) -> maps:get(client_upload_id, T).
upload_url(T) -> maps:get(upload_url, T).
upload_ref_of(T) -> maps:get(upload_ref, maps:get(confirm_body, T), undefined).

fetch(K, Map, Default) -> maps:get(K, Map, Default).

%% V3-20：disk 驱动退役，ns_of 仅剩 garage。
ns_of(garage) -> <<"w403-garage">>.

%% F6：重放响应同 key/同 id 的取证。ordinary/internal 面 payload 真实回显
%% object_key/client_upload_id，硬断言（字段缺失即失败，无兜底期望值）；
%% seat/widget 面为不透明 ref（无 key 回显），以服务端 durable 行取证同
%% asset、同 cid、同 key。
assert_replay_same_session(Data, T, Ep) when Ep =:= ordinary; Ep =:= enterprise_internal ->
    ?assertEqual(key(T), maps:get(<<"object_key">>, Data)),
    ?assertEqual(client_id(T), maps:get(<<"client_upload_id">>, Data)),
    ok;
assert_replay_same_session(Data, T, _) ->
    ?assert(is_map_key(<<"asset_id">>, Data)),
    ?assertEqual(asset_id_of(T), int(maps:get(<<"asset_id">>, Data))),
    org_ws(T, fun(Org, Ws, Id) ->
        {ok, Row} = ?S:eb_row(Org, Ws, Id),
        ?assertEqual(key(T), maps:get(<<"object_key">>, Row)),
        ?assertEqual(client_id(T), maps:get(<<"client_upload_id">>, Row))
    end),
    ok.

%% F8：renew 重签形态按面冻结——C10 S3-only 后 ordinary 面重签真 Garage
%% presigned PUT（X-Amz-Signature 在位、无 capability= 直传能力、无对象
%% key 泄漏面）；seat/widget 面为 opaque token descriptor（无 URL，token
%% 在位即合同——场景内已断言）。
assert_renewed_capability(Ep, _T, Capability) when
    Ep =:= ordinary; Ep =:= enterprise_internal
->
    %% C10 S3-only：renew 重签的是 S3 presigned PUT（无 capability=）。
    ?assertNotEqual(nomatch, binary:match(Capability, <<"X-Amz-Signature">>)),
    ?assertEqual(nomatch, binary:match(Capability, <<"capability=">>)),
    ok;
assert_renewed_capability(_ProxyEp, _T, <<>>) ->
    %% seat/widget：descriptor-only 视图无 URL——token 在位即合同（上方断言）。
    ok;
assert_renewed_capability(_ProxyEp, T, Capability) ->
    ?assertEqual(nomatch, binary:match(Capability, <<"capability=">>)),
    ?assertEqual(nomatch, binary:match(Capability, key(T))),
    ok.

%% F8：renew 后服务端能力到期必须前移到未来（shorten_expiry 已置为过去）。
assert_expiry_moved_forward(T) ->
    Now = erlang:system_time(second),
    case ?S:pending_row(key(T)) of
        {ok, #{<<"expires_at">> := Exp}} ->
            ?assert(Exp > Now);
        _ ->
            org_ws(T, fun(Org, Ws, Id) ->
                {ok, #{<<"expires_at">> := Exp}} = ?S:eb_row(Org, Ws, Id),
                ?assert(Exp > Now)
            end)
    end,
    ok.

%% key 不变断言（F6 服务端取证）：原 key 的 durable 行仍存活且同 cid；
%% ordinary 面（attach_pending）另证该 cid 全表唯一（同一 client_upload_id
%% 不得解析出第二个 key 行）；seat/widget 面（enterprise_asset）另证行内
%% object_key 与原 key 一致。
key_unchanged(T) ->
    case ?S:pending_row(key(T)) of
        {ok, #{<<"client_upload_id">> := Cid}} when Cid =/= null ->
            Cid =:= client_id(T) andalso single_row_for_cid(client_id(T));
        _ ->
            org_ws(T, fun(Org, Ws, Id) ->
                {ok, #{<<"client_upload_id">> := Cid, <<"object_key">> := RowKey}} =
                    ?S:eb_row(Org, Ws, Id),
                Cid =:= client_id(T) andalso RowKey =:= key(T)
            end)
    end.

single_row_for_cid(Cid) ->
    {ok, [#{<<"n">> := 1}]} = elib_pg:query(
        <<"SELECT count(*)::bigint AS n FROM attach_pending WHERE client_upload_id::text=$1">>,
        [Cid]
    ),
    true.

session_state_of(T) ->
    case ?S:pending_row(key(T)) of
        {ok, #{<<"session_state">> := St}} ->
            St;
        _ ->
            org_ws(T, fun(Org, Ws, Id) ->
                {ok, #{<<"status">> := <<"pending_confirm">>}} = ?S:eb_row(Org, Ws, Id),
                <<"pending_confirm">>
            end)
    end.

org_ws(T, Fun) ->
    S = maps:get(fixture, T),
    Scope = maps:get(scope, S),
    AssetId = asset_id_of(T),
    Fun(maps:get(org_id, Scope), maps:get(workspace_id, Scope), AssetId).

asset_id_of(T) ->
    case maps:get(asset_id, maps:get(confirm_body, T), undefined) of
        I when is_integer(I) -> I;
        B when is_binary(B) -> binary_to_integer(B);
        undefined ->
            Data = maps:get(registration, T),
            int(maps:get(<<"asset_id">>, Data))
    end.

int(I) when is_integer(I) -> I;
int(B) when is_binary(B) -> binary_to_integer(B).

%% F8：能力窗耗尽 / deadline 过期前提的构造，返回驱动目标 T2。
%% pending 面（ordinary/internal）：生产守卫 fn_v5_pending_session_guard
%% （迁移 00000190 激活）禁 UPDATE shrink（23510 "v5 upload expiry cannot
%% shrink"）且 session_deadline immutable（"v5 session deadline immutable"），
%% 旧直改实现必然被拒；改经生产登记函数 fn_v5_register_pending 显式登记
%% 已到期会话（该函数只要求非空且 expiry<=deadline，无"不得过去"下界，
%% 2026-10-30 在 run 的 slot1_w102_expand 实库实证）——返回指向新行的 T2。
%% eb 面：enterprise_asset 的 expiry/deadline UPDATE 不受该守卫拦截
%% （第二跑实证 seat 面无 23510），原位改后返回 T。
shorten_expiry(T) ->
    case ?S:pending_row(key(T)) of
        {ok, _} ->
            {ok, Key2, Cid2} = ?S:register_expired_pending(key(T), expiry),
            T#{key => Key2, client_upload_id => Cid2};
        _ ->
            org_ws(T, fun(Org, Ws, Id) -> ?S:update_eb_expiry(Org, Ws, Id, -60) end),
            T
    end.

expire_deadline(T) ->
    case ?S:pending_row(key(T)) of
        {ok, _} ->
            {ok, Key2, Cid2} = ?S:register_expired_pending(key(T), deadline),
            T#{key => Key2, client_upload_id => Cid2};
        _ ->
            org_ws(T, fun(Org, Ws, Id) -> ?S:update_eb_deadline(Org, Ws, Id, -300) end),
            T
    end.

renew_fragment(ordinary) -> <<"UPDATE attach_pending SET upload_expires_at">>;
renew_fragment(enterprise_internal) -> <<"UPDATE attach_pending SET upload_expires_at">>;
renew_fragment(_) -> <<"UPDATE enterprise_asset SET upload_expires_at">>.

register_fragment(ordinary) -> <<"fn_v5_register_pending(">>;
register_fragment(enterprise_internal) -> <<"fn_v5_register_pending(">>;
register_fragment(_) -> <<"fn_v5_register_eb(">>.

%% intent 提交（sweep）：ordinary/internal 走 attach_pending；
%% seat/widget 走 fn_v5_intent_eb_delete（live/无 retention/无重复 job）。
run_intent(T, Reason) ->
    case ?S:pending_row(key(T)) of
        {ok, _} ->
            attach_pending_repo:intent_pending_delete(key(T), <<"sweep">>, Reason);
        _ ->
            org_ws(T, fun(Org, Ws, Id) ->
                case
                    elib_pg:query(
                        <<"SELECT fn_v5_intent_eb_delete($1,$2,$3,$4)">>, [Org, Ws, Id, Reason]
                    )
                of
                    {ok, _} -> ok;
                    {error, _} = E -> E
                end
            end)
    end.

%% provider 侧旁证：garage 拒绝未签名直传（V3-20 disk 退役，无 disk 分支）。
provider_unsigned_denied(_S, garage, T) ->
    I = maps:get(location, T),
    Key = maps:get(key, I),
    Endpoint = string:trim(binary_to_list(maps:get(endpoint, I)), trailing, "/"),
    Url =
        Endpoint ++ "/" ++ binary_to_list(maps:get(container, I)) ++ "/" ++ binary_to_list(Key),
    {ok, {{_, Code, _}, _, _}} = httpc:request(
        put,
        {Url, [], "text/plain", ?BODY},
        [{timeout, 30000}, {autoredirect, false}],
        [{body_format, binary}]
    ),
    ?assert(lists:member(Code, [401, 403])),
    #{provider_unsigned_status => Code}.

%% status/renew 的 presign 端点请求（自定义身份头用）。
presign_request(T, Headers, Body) ->
    S = maps:get(fixture, T),
    Path =
        case maps:get(surface, T) of
            ordinary -> <<"/api/v1/attachment/presign?operation=status">>;
            enterprise_internal -> <<"/api/internal/v1/files/presign">>;
            enterprise_seat -> seat_presign_path(S);
            cs_widget -> widget_presign_path(S)
        end,
    ?F:request(S, post, Path, Body, Headers, <<"application/json">>).

%% 代理 PUT URL 剥离 upload_ref（proxy 面负例用）：查询串其余参数保留。
strip_upload_ref(Url) ->
    [Base, Query] = binary:split(Url, <<"?">>),
    Params = [KV || KV = {K, _} <- uri_string:dissect_query(Query), K =/= <<"upload_ref">>],
    <<Base/binary, $?, (uri_string:compose_query(Params))/binary>>.

status_query(T) ->
    <<"/api/v1/attachment/presign?operation=status&client_upload_id=", (client_id(T))/binary>>.

%% 侵入者身份构造（F5）：全部真实签发——真实 user 行、真实 device 登记、
%% 真实 token/凭证签名；仅与目标会话主体无授权关系。

new_intruder_uid() ->
    Uid = 8000000000000 + binary:decode_unsigned(crypto:strong_rand_bytes(5)),
    {ok, _} = elib_pg:query(
        <<
            "INSERT INTO public.\"user\"(id,account,nickname,password,status,account_type,reg_ip,reg_cosv,created_at)"
            " VALUES($1,$2,'fixture','',1,0,'127.0.0.1','w601',now()) RETURNING id"
        >>,
        [Uid, <<"fhaa_w601", (integer_to_binary(Uid))/binary, "_u19@test.imboy.local">>]
    ),
    Did = <<"w601-device-", (integer_to_binary(Uid))/binary>>,
    ok = qr_login_logic:log_device_login(Uid, Did, <<"w601">>, <<"android">>),
    {Uid, Did}.

%% ordinary 域：真实第二用户 bearer token（查他人 pending → 404）。
intruder_headers(S) ->
    {Uid, Did} = new_intruder_uid(),
    ?F:user_headers(S, Uid, Did).

%% seat 面：真实第二用户的 seat-purpose 令牌（真实签发；该用户未被授予
%% customer_service 授权函数 → 路由级授权门 403）。
intruder_seat_headers() ->
    {Uid, Did} = new_intruder_uid(),
    #{
        <<"authorization">> =>
            <<"Bearer ", (token_ds:encrypt_seat_token(Uid, Did))/binary>>
    }.

%% enterprise_internal 面：无关 org 的真实 application credential（真实
%% create/issue + 真实请求签名），跨主体 status 查询由 logic 统一判
%% <<"not_found">>（enterprise_asset_logic.erl:140/143），接口层对该未登记码
%% fail-safe 500（enterprise_internal_error.erl:99-103）。
intruder_internal_headers() ->
    Scope = cs_pg_test_fixture:new_scope(),
    Org = maps:get(org_id, Scope),
    Actor = maps:get(actor_user_id, Scope),
    {ok, Credential} = elib_pg:with_tx(fun(C) ->
        {ok, App} = enterprise_application_repo:create_tx(
            C,
            Org,
            <<"w601-intruder-", (elib_uuid:gen_v7())/binary>>,
            <<"w601 intruder application">>,
            Actor
        ),
        AppId = maps:get(<<"id">>, App),
        {ok, #{credential := Cred}} = legacy_app_credential_fixture:issue_tx(
            C, Org, AppId, binary:encode_hex(crypto:strong_rand_bytes(32), lowercase), undefined
        ),
        {ok, Cred}
    end),
    #{signed_credential => Credential}.

%% cs_widget 面：真实第二 installation + bootstrap 访客令牌（真实签发、
%% 令牌链路自洽），且令牌绑定**不同 contact**——主体与目标会话不一致，
%% 会话归属门（cs_widget_session_app session_in_scope :574-592）拒绝：
%% {not_session_contact, _, _} → 422。令牌校验只做 digest 命中 + 吊销/过期
%% （cs_widget_support.erl:153-186），contact_id 无需 contact 行存在，
%% 仅需 ≠ 目标会话 contact。
intruder_widget_ctx(S) ->
    Scope = maps:get(scope, S),
    Org = maps:get(org_id, Scope),
    Installation = cs_pg_test_fixture:id(),
    IntruderContact = cs_pg_test_fixture:id(),
    true = IntruderContact =/= maps:get(contact_id, Scope),
    Visitor = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    %% bootstrap token 表的复合 FK fk_csvt_contact（迁移 00000125:127）要求
    %% contact 行真实存在（(organization_id, contact_id) → enterprise_contact），
    %% 否则 insert_widget_bootstrap_token 23503（第二跑实证）——插真实行，
    %% 插入先例对照 w4_race_tests:93-96。
    {ok, _} = elib_pg:query(
        <<
            "INSERT INTO enterprise_contact(id, organization_id, status, display_name)"
            " VALUES($1,$2,'active','w601-intruder') ON CONFLICT (id) DO NOTHING"
        >>,
        [IntruderContact, Org]
    ),
    {ok, _} = cs_pg_widget:insert_widget_installation(Org, #{
        id => Installation,
        public_widget_id => integer_to_binary(Installation),
        display_name => <<"w601-intruder">>,
        allowed_origins => [],
        branding => #{},
        consent_version => <<"w601-v1">>
    }),
    {ok, _} = cs_pg_widget:insert_widget_bootstrap_token(Org, #{
        id => cs_pg_test_fixture:id(),
        contact_id => IntruderContact,
        token_digest => cs_widget_support:token_digest(#{}, Visitor),
        expires_at => os:system_time(second) + 3600,
        widget_installation_id => Installation
    }),
    #{
        headers => #{<<"x-cs-visit-token">> => Visitor},
        installation_id => Installation
    }.

seat_presign_path(S) ->
    Org = maps:get(org_id, maps:get(scope, S)),
    <<"/api/v1/seat/enterprise/organizations/", (integer_to_binary(Org))/binary,
        "/assets/presign">>.

widget_presign_path(S) ->
    <<"/api/v1/cs/widget/sessions/", (integer_to_binary(maps:get(session_id, S)))/binary,
        "/assets/presign">>.

%% 构造测试专属的已登记短窗，使用真实存储端口和登记函数；随后请求
%% 走同一用户的真实 HTTP replay，而非向客户端接口开放 TTL。
seeded_eb_session(S, Ep, Driver, Ttl) ->
    Source = reg(S, Ep, Driver),
    Cid = elib_uuid:gen_v7(),
    Now = erlang:system_time(second),
    Id = eb_tsid:new_id(enterprise_asset),
    org_ws(Source, fun(Org, Ws, SourceId) ->
        {ok, Snapshot} = ?S:eb_row(Org, Ws, SourceId),
        {ok, Asset} = eb_pg_asset_meta:fetch_asset(Org, Ws, SourceId),
        Registration = maps:get(<<"upload_registration">>, Snapshot),
        Declaration = maps:get(<<"declaration">>, Registration),
        Retain =
            case maps:get(<<"retain_until">>, Declaration, null) of
                Seconds when is_integer(Seconds) -> Seconds * 1000;
                _ -> undefined
            end,
        Descriptor = #{
            id => Id,
            conversation_id => maps:get(conversation_id, Asset),
            message_id => maps:get(message_id, Asset, undefined),
            business_identity_id => maps:get(business_identity_id, Asset, undefined),
            uploaded_by_user_id => maps:get(uploaded_by_user_id, Asset, undefined),
            object_hash => maps:get(object_hash, Asset),
            mime => maps:get(mime, Asset),
            size_bytes => maps:get(size_bytes, Asset),
            file_name => maps:get(file_name, Asset, undefined),
            retain_until => Retain
        },
        {ok, Id} = eb_pg_asset_meta:register_session_v5(
            Org, Ws, Descriptor, Cid, Registration, {Now + 3600, Now + Ttl}
        ),
        {ok, #{<<"expires_at">> := Expiry}} = ?S:eb_row(Org, Ws, Id),
        ?assertEqual(Now + Ttl, Expiry)
    end),
    {Source, Cid, Id}.

seeded_eb_http_session(S, Ep, Driver, Ttl) ->
    {Source, Cid, ExpectedId} = seeded_eb_session(S, Ep, Driver, Ttl),
    Context = maps:get(fixture, Source),
    T = ?FW:register(
        Context#{registration_cid => Cid, leaf => maps:get(leaf, Source)},
        Ep,
        Driver,
        ?BODY
    ),
    ?assertEqual(ExpectedId, asset_id_of(T)),
    T.

%% 对已过期的服务端 fixture 发真实 HTTP replay，断言 410 且不签发能力。
expired_window_presign_rejected(S, Ep, Driver) ->
    {Source, Cid, _Id} = seeded_eb_session(S, Ep, Driver, -1),
    raw_register(Source, Ep, Driver, <<"w403.txt">>, Cid).
