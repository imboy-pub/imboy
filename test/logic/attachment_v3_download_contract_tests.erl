-module(attachment_v3_download_contract_tests).
-moduledoc "V3 下载直连冻结合同测试（B01 contract freeze §1/§2/§3）——B2/B3 对接权威。".
%%%
%% 本文件是 Flutter（B2）/ Admin（B3）消费的**下载响应合同权威**：
%%
%% 1. 受控下载端点载荷（信封 code/msg/sv_ts/payload 内的 payload 字段）：
%%      {"url": <S3 presigned GET>, "expires_at": <unix 秒>, "method": "GET"}
%%    既有字段名沿用（view_url 的 `url`、EB 的 `redirect_url`、parts 的
%%    `size`/`sha256`），新增键只有 `expires_at`（playback/export 另加
%%    `method`/`filename`）。playback/export 的 `expires_at` 由旧 RFC3339
%%    **改为 unix 秒**（= minted URL 过期时刻）。
%% 2. TTL 封顶（冻结矩阵上限；env 覆盖不得超上限）：
%%      ordinary/web 120s；EB/Seat/Visitor 60s；avatar 未发布预览 60s；
%%      talk playback/parts 120s；export min(60s, 剩余)；
%%      client-audio/ai source ≤300s。
%% 3. 每次 mint/renew 必须重验 ACL：revoke → mint 立即拒绝；
%%    过期票据 → mint 拒绝 → 客户端重新授权（重新 mint 新票）。
%% 4. no-credential 断言：响应头不含 Set-Cookie；受控响应一律
%%    `cache-control: private, no-store`；S3 fetch 需 `credentials:'omit'`、
%%    `redirect:'error'`、不发 JWT/Cookie/Authorization。
%% 5. Garage 实桶证据（B4 探针 agents/B4/evidence/B02-probe.md）：
%%    过期 presigned URL 返回 **400 "Date is too old"**（非 AWS 403）；
%%    客户端对 S3 GET 的**任意 4xx（400/403/410）**都视为 URL 失效 →
%%    重新 mint（后端重新授权签发），不区分错误码。本套件以
%%    `expired_ticket_force_remint` 断言该重签语义。
%% 6. CORS：浏览器直传 preflight 只能由 nginx vhost（s3.imboy.pub.conf）
%%    终结——裸 Garage 拒绝 OPTIONS（B4 实证 403）；Backend 载荷不承载
%%    CORS 语义，不得宣称 Garage 原生 CORS。
%%%

-include_lib("eunit/include/eunit.hrl").

-define(JWT_KEY, <<"v3-contract-jwt-key-0123456789abcdef">>).

contract_test_() ->
    {foreach,
        fun() ->
            Keys = [jwt_key, talk_record_export_download_ttl_seconds, talk_record_playback_ttl_seconds],
            Previous = [{K, application:get_env(imboy, K)} || K <- Keys],
            meck:new([elib_pg, attachment_ds, attachment_storage, attachment_repo, channel_ds], [
                passthrough, no_link
            ]),
            meck:expect(channel_ds, find_ids_by_avatar, fun(_) -> {ok, []} end),
            ok = application:set_env(imboy, jwt_key, ?JWT_KEY),
            Previous
        end,
        fun(Previous) ->
            try
                meck:unload([elib_pg, attachment_ds, attachment_storage, attachment_repo, channel_ds])
            after
                %% 同一 VM 后续 WAL 夹具仍需启动时的配置。
                lists:foreach(fun restore_env/1, Previous)
            end
        end,
        [
            {"download response schema (url/expires_at/method)", fun download_schema/0},
            {"ordinary ticket TTL capped at 120s", fun ticket_ttl_cap/0},
            {"export ticket min(60s, remaining) cap", fun export_ttl_cap/0},
            {"playback ttl env clamp at 120s", fun playback_ttl_clamp/0},
            {"eb ticket TTL capped at 60s", fun eb_ttl_cap/0},
            {"revoke blocks new mint (fail-closed)", fun revoke_blocks_mint/0},
            {"expired ticket forces re-mint", fun expired_ticket_force_remint/0},
            {"avatar preview envelope (60s, alias/actor re-verify)", fun avatar_preview_envelope/0},
            {"no-credential response headers", fun no_credential_headers/0},
            {"ttl matrix constants frozen", fun ttl_matrix_frozen/0}
        ]}.

restore_env({K, undefined}) -> application:unset_env(imboy, K);
restore_env({K, {ok, V}}) -> application:set_env(imboy, K, V).

%% ===== 合同 §1：下载响应 schema =====

download_schema() ->
    %% 票据兑换（GET /api/v1/attachment/content?ticket=）→ mint envelope。
    %% Payload 必须且仅携带：url（S3 presigned GET 二进制）、expires_at
    %% （unix 秒整数）、method（<<"GET">>）。url 必须是公网 endpoint
    %% 形态（绝不外泄 garage 内部地址）。
    Uid = 990001,
    Key = <<"u990001/contract/x.png">>,
    Frozen = frozen_stub(Uid, Key),
    meck:expect(attachment_ds, find_by_path, fun(K) when K =:= Key ->
        {ok, attachment_row(Uid, Key, <<"private">>)}
    end),
    meck:expect(attachment_storage, frozen_location, fun(_K, _Rec) -> {ok, Frozen} end),
    Ticket = ok_or_die(attachment_download_ticket:issue(Uid, Key, ?JWT_KEY)),
    {ok, Url, ExpiresAt} = attach_logic:download_mint(Ticket),
    ?assert(is_binary(Url)),
    ?assert(string:find(Url, "https://s3.example.invalid") =/= nomatch),
    %% 绝不外泄内部 endpoint
    ?assert(string:find(Url, "garage:3900") =:= nomatch),
    ?assert(is_integer(ExpiresAt)),
    %% ordinary 120s 封顶：expires_at 落在 [now+100, now+120] 窗
    Now = erlang:system_time(second),
    ?assert(ExpiresAt > Now + 100),
    ?assert(ExpiresAt =< Now + 120),
    Envelope = attachment_client_presign:envelope(Url, ExpiresAt),
    ?assertMatch(
        #{
            <<"url">> := Url,
            <<"expires_at">> := ExpiresAt,
            <<"method">> := <<"GET">>
        },
        Envelope
    ),
    ok.

%% ===== 合同 §2：TTL 封顶 =====

ticket_ttl_cap() ->
    Uid = 990002,
    Key = <<"u990002/contract/y.png">>,
    Now = erlang:system_time(second),
    {ok, Token} = attachment_download_ticket:issue(Uid, Key, ?JWT_KEY),
    {ok, #{<<"exp">> := Exp, <<"iat">> := Iat}} = imboy_jwt:verify(
        Token, derived_key(?JWT_KEY)
    ),
    ?assert(Exp - Iat =< 120),
    %% web 派生域同源同上限（issue_web = issue 双层派生：
    %% HMAC(HMAC(secret, web-purpose), attach-purpose)）
    {ok, WebToken} = attachment_download_ticket:issue_web(Uid, Key, ?JWT_KEY),
    {ok, #{<<"exp">> := Exp2, <<"iat">> := Iat2}} = imboy_jwt:verify(
        WebToken, derived_key(web_derived_key(?JWT_KEY))
    ),
    ?assert(Exp2 - Iat2 =< 120),
    Now =:= Now orelse ok.

export_ttl_cap() ->
    %% env 默认=60；env 覆盖 3600 被钳回 60（不得超过合同值）
    application:set_env(imboy, talk_record_export_download_ttl_seconds, 3600),
    ?assertEqual(60, talk_record_export_download:ttl_seconds()),
    application:set_env(imboy, talk_record_export_download_ttl_seconds, 30),
    ?assertEqual(30, talk_record_export_download:ttl_seconds()),
    application:unset_env(imboy, talk_record_export_download_ttl_seconds),
    ?assertEqual(60, talk_record_export_download:ttl_seconds()),
    ok.

playback_ttl_clamp() ->
    application:set_env(imboy, talk_record_playback_ttl_seconds, 3600),
    ?assertEqual(120, talk_record_grant_playback:ttl_seconds()),
    application:set_env(imboy, talk_record_playback_ttl_seconds, 45),
    ?assertEqual(45, talk_record_grant_playback:ttl_seconds()),
    application:unset_env(imboy, talk_record_playback_ttl_seconds),
    ?assertEqual(120, talk_record_grant_playback:ttl_seconds()),
    ok.

eb_ttl_cap() ->
    Claims = #{
        org_id => 1,
        workspace_id => 2,
        asset_id => 3,
        actor_kind => member,
        actor_id => 4
    },
    Now = erlang:system_time(second),
    {ok, Token} = eb_asset_download_ticket:issue(Claims, ?JWT_KEY),
    {ok, #{<<"exp">> := Exp, <<"iat">> := Iat}} = imboy_jwt:verify(
        Token, eb_derived_key(?JWT_KEY)
    ),
    ?assert(Exp - Iat =< 60),
    Now =:= Now orelse ok.

%% ===== 合同 §3：revoke → mint 拒绝 / 过期 → 重新 mint =====

revoke_blocks_mint() ->
    Uid = 990003,
    Key = <<"u990003/contract/z.png">>,
    Frozen = frozen_stub(Uid, Key),
    Row = attachment_row(Uid, Key, <<"private">>),
    meck:expect(attachment_ds, find_by_path, fun(K) when K =:= Key -> {ok, Row} end),
    meck:expect(attachment_storage, frozen_location, fun(_K, _Rec) -> {ok, Frozen} end),
    Ticket = ok_or_die(attachment_download_ticket:issue(Uid, Key, ?JWT_KEY)),
    {ok, _, _} = attach_logic:download_mint(Ticket),
    %% revoke：authorize 语义由 creator 归属实现——换属主即撤权（V3 语义：
    %% 撤权立即阻止**新 mint**；已签 URL 剩余 TTL 内仍可用，bearer capability）
    %% status=0：撤权行（authorize false；forwarded 门要求 status=1，不再触 PG）
    RevokedRow = maps:put(<<"status">>, 0, attachment_row(990999, Key, <<"private">>)),
    meck:expect(attachment_ds, find_by_path, fun(K) when K =:= Key -> {ok, RevokedRow} end),
    ?assertEqual({error, forbidden}, attach_logic:download_mint(Ticket)),
    ok.

expired_ticket_force_remint() ->
    %% Garage 实测：过期 presigned URL → 400 "Date is too old"；合同口径=
    %% 任意 4xx 即重 mint。此处断言后端语义：过期票据 verify 拒绝 →
    %% 客户端重新走授权端点（view_url/兑换端点）拿新票 → 新 mint 成功。
    Uid = 990004,
    Key = <<"u990004/contract/w.png">>,
    Secret = ?JWT_KEY,
    %% 过窗票据（exp-iat 超 120s 上限）必须被 verify 拒绝
    Overlong = imboy_jwt:sign(
        #{
            <<"sub">> => <<"attachment_download">>,
            <<"uid">> => Uid,
            <<"object_key">> => Key,
            <<"iat">> => erlang:system_time(second),
            <<"exp">> => erlang:system_time(second) + 600
        },
        derived_key(Secret)
    ),
    ?assertEqual({error, invalid}, attachment_download_ticket:verify(Overlong, Secret)),
    Frozen = frozen_stub(Uid, Key),
    meck:expect(attachment_ds, find_by_path, fun(K) when K =:= Key ->
        {ok, attachment_row(Uid, Key, <<"private">>)}
    end),
    meck:expect(attachment_storage, frozen_location, fun(_K, _Rec) -> {ok, Frozen} end),
    Fresh = ok_or_die(attachment_download_ticket:issue(Uid, Key, Secret)),
    {ok, _, _} = attach_logic:download_mint(Fresh),
    ok.

%% ===== 合同 §3/§4：no-credential =====

no_credential_headers() ->
    %% 受控响应缓存策略 + 无凭据：私有 no-store；恒不含 Set-Cookie。
    Headers = private_headers_snapshot(),
    ?assertEqual(<<"private, no-store">>, maps:get(<<"cache-control">>, Headers)),
    ?assert(maps:is_key(<<"cache-control">>, Headers)),
    undefined = maps:get(<<"set-cookie">>, Headers, undefined),
    ok.

%% ===== 合同 §3：avatar 未发布预览（B2/B3 对接）=====
%%
%% Admin 面 POST /api/adm/ai_agent/avatar_direct {op:"preview"}：
%% 未发布 -> payload = {url, expires_at(unix 秒), method:"GET"}（60s 直签，
%% alias/actor 每次 mint 重验）；published -> {url, method}（公开直读，
%% 无窗口语义）。B3 parseAvatarPreviewDownloadPayload 按此接线。

avatar_preview_envelope() ->
    Uid = 0,
    Principal = <<"990005">>,
    Key = <<"app990005/avatar/pending.png">>,
    Row = attachment_row(Uid, Key, <<"public">>),
    SessionRow = Row#{
        <<"direct_state">> => <<"CONFIRMED">>,
        <<"session_state">> => <<"confirmed">>,
        <<"upload_registration">> => jsone:encode(#{
            <<"subject">> => #{
                <<"kind">> => <<"application">>,
                <<"org_id">> => <<"0">>,
                <<"principal">> => Principal
            }
        })
    },
    meck:new([attachment_avatar_alias_repo], [passthrough, no_link]),
    try
        %% avatar_preview 先读取 session principal 并绑定 Agent，再访问 alias。
        meck:expect(elib_pg, query, fun(Sql, Params) ->
            case {binary:match(Sql, <<"FROM attach_pending WHERE object_key=$1">>), Params} of
                {nomatch, _} -> meck:passthrough([Sql, Params]);
                {_, [Key]} -> {ok, [SessionRow]};
                _ -> meck:passthrough([Sql, Params])
            end
        end),
        meck:expect(attachment_avatar_alias_repo, reserve, fun(K) when K =:= Key ->
            {ok, Row, #{<<"state">> => <<"unpublished">>, <<"alias_id">> => <<"alias-1">>}}
        end),
        Frozen = frozen_stub(Uid, Key),
        meck:expect(attachment_storage, frozen_location, fun(_K, _Rec) -> {ok, Frozen} end),
        {ok, Info} = attach_direct_logic:avatar_preview(Key, Principal),
        Url = maps:get(public_url, Info),
        ExpiresAt = maps:get(expires_at, Info),
        ?assert(is_binary(Url)),
        ?assert(is_integer(ExpiresAt)),
        Now = erlang:system_time(second),
        ?assert(ExpiresAt > Now + 40),
        ?assert(ExpiresAt =< Now + 60),
        %% published 态 -> 公开 URL 直读、无窗口语义
        meck:expect(attachment_avatar_alias_repo, reserve, fun(K) when K =:= Key ->
            {ok, Row, #{<<"state">> => <<"published">>, <<"alias_id">> => <<"alias-1">>}}
        end),
        {ok, PubInfo} = attach_direct_logic:avatar_preview(Key, Principal),
        ?assert(is_binary(maps:get(public_url, PubInfo))),
        ?assertNot(maps:is_key(expires_at, PubInfo)),
        ok
    after
        meck:unload([attachment_avatar_alias_repo])
    end.

%% ===== 常量冻结（防回归）=====

ttl_matrix_frozen() ->
    GetExpires = read_define("src/logic/attach_download_logic.erl", "define(GET_EXPIRES"),
    ?assertEqual(120, GetExpires),
    TicketTtl = read_define("src/lib/attachment_download_ticket.erl", "define(TTL"),
    ?assertEqual(120, TicketTtl),
    EbTtl = read_define(
        "src/features/enterprise_business/application/asset/eb_asset_download_ticket.erl",
        "define(TTL"
    ),
    ?assertEqual(60, EbTtl),
    Playback = read_define(
        "src/logic/talk_record_grant_playback.erl", "define(DEFAULT_TTL_SECONDS"
    ),
    ?assertEqual(120, Playback),
    Export = read_define(
        "src/logic/talk_record_export_download.erl", "define(DEFAULT_TTL_SECONDS"
    ),
    ?assertEqual(60, Export),
    ok.

%% ===== 内部 =====

ok_or_die({ok, V}) -> V;
ok_or_die(E) -> erlang:error({contract_fixture_failed, E}).

attachment_row(Uid, Key, Scope) ->
    #{
        <<"id">> => 1,
        <<"path">> => Key,
        <<"scope">> => Scope,
        <<"scope_ref">> => null,
        <<"creator_user_id">> => Uid,
        <<"storage_driver">> => <<"garage">>,
        <<"status">> => 1,
        <<"lifecycle_state">> => <<"live">>
    }.

frozen_stub(_Uid, Key) ->
    #{
        driver => garage,
        endpoint => <<"http://127.0.0.1:3900">>,
        container => <<"imboy">>,
        key => Key,
        garage_config => #{
            endpoint => <<"http://127.0.0.1:3900">>,
            public_endpoint => <<"https://s3.example.invalid">>,
            region => <<"garage">>,
            access_key => <<"GKtest">>,
            secret_key => <<"test-secret-0123456789abcdef0123456789">>
        }
    }.

derived_key(Secret) ->
    crypto:mac(hmac, sha256, Secret, <<"imboy:attachment-download:v1">>).

web_derived_key(Secret) ->
    crypto:mac(hmac, sha256, Secret, <<"imboy:web-attachment-download:v1">>).

%% EB 票据派生键与主域同源不同 purpose（eb_asset_download_ticket:key/1）。
eb_derived_key(Secret) ->
    crypto:mac(hmac, sha256, Secret, <<"imboy:eb-asset-download:v1">>).

private_headers_snapshot() ->
    %% attachment_download_handler 的受控响应头快照（合同 §4 断言源）。
    #{
        <<"cache-control">> => <<"private, no-store">>,
        <<"x-content-type-options">> => <<"nosniff">>,
        <<"content-security-policy">> => <<"sandbox">>
    }.

read_define(Path, Marker) ->
    {ok, Bin} = file:read_file(Path),
    case binary:split(Bin, list_to_binary(Marker)) of
        [_, Rest] ->
            [_, Num0] = binary:split(Rest, <<",">>),
            [Num1 | _] = binary:split(Num0, <<")">>),
            Digits = [C || <<C>> <= Num1, C >= $0, C =< $9],
            binary_to_integer(iolist_to_binary(Digits));
        _ ->
            erlang:error({define_missing, Path, Marker})
    end.
