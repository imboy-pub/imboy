-module(imboy_boot_config).
-moduledoc """
启动期配置完整性/一致性守卫（IMBOY-PG30 拆分，2026-12-16）。

从 imboy_app 迁出的跨域 fail-fast 守卫：strict 环境凭据齐全性
（API 鉴权开关 / 极光推送 / 短信 / super_account 与 PG 密码 / 支付网关 /
插件签名）、drain 停机预算与 /readyz 探针预算合法性。各配置的消费者
分属不同域，但它们同属「启动期一次性、非法即拒启」的守卫语义，集中
一处与 deploy/preflight.sh 的同判口径对齐。
""".

-export([validate_runtime_config/0]).
-export([validate_drain_config/0]).
-export([validate_probe_budgets/0]).

-include("log.hrl").

-spec validate_runtime_config() -> ok.
validate_runtime_config() ->
    case imboy_secret_policy:is_strict_env(imboy_secret_policy:runtime_env()) of
        true ->
            %% 生产环境必须配置的敏感项
            %% LT-06：jwt_key / postgre_aes_key / adm_cookie_secret 三类核心
            %% secret 由 imboy_secret_policy 统一校验（存在 + 最小长度 + 两两互异）
            case imboy_secret_policy:validate_strict() of
                ok -> ok;
                {error, Reason} -> erlang:error(Reason)
            end,
            ok = imboy_secret_policy:ensure_required_secret(solidified_key),
            ok = imboy_secret_policy:ensure_required_secret(solidified_key_iv),
            ok = imboy_secret_policy:ensure_required_secret(password_salt),
            ok = imboy_secret_policy:ensure_required_file(login_rsa_pub_key_file),
            ok = imboy_secret_policy:ensure_required_file(login_rsa_priv_key_file),
            %% API 签名验证开关在生产环境必须显式开启
            ok = ensure_api_auth_switch_on(),
            %% 若启用了推送通知，则极光凭据不可为空
            ok = ensure_jpush_if_push_enabled(),
            %% 若启用了短信，则平台凭据不可为空
            ok = ensure_sms_if_enabled(),
            %% 验证数据库密码不是默认值（pg_conf + super_account 同步检查）
            ok = imboy_secret_policy:ensure_pg_password_not_default(),
            ok = ensure_super_account_password_not_default(),
            %% 外部支付网关未启用时，整段网关校验不适用 —— 端点已在 handler
            %% 层返回 ?ERR_FEATURE_DISABLED，不存在"零验签通道"可言。
            %% 此前无条件校验，导致没有真实商户凭据的部署方**根本装不起来**：
            %% sandbox 在 strict 环境 fail-fast，live 又缺凭据 fail-fast。
            ok = ensure_payment_gateway_config(),
            %% SEC-02（审计 #44）：商务版（product_profile=enterprise）强制
            %% 插件可信签名 —— 强制档位下没有有效可信公钥属于不完备部署
            %% （install 必然全部 no_trusted_keys 拒绝），启动即拒。
            %% community 默认宽松（lifecycle 默认关闭，不受影响）。
            ok = ensure_plugin_signature_config(),
            ok;
        false ->
            ok
    end.

-spec validate_drain_config() -> ok.
validate_drain_config() ->
    case application:get_env(imboy, drain_timeout_ms, 5000) of
        N when is_integer(N), N >= 0, N =< 60000 ->
            ok;
        Bad ->
            logger:error(
                "[imboy] invalid {imboy, drain_timeout_ms} = ~p: expected an integer "
                "in 0..60000 (milliseconds). Refusing to start with an unusable "
                "drain budget.",
                [Bad]
            ),
            erlang:error({invalid_config, drain_timeout_ms, Bad})
    end.

%% @doc T02（R2 review）：/readyz 探针预算键启动期校验。两键为
%% 0..600000 的整数（毫秒）；负数会让 pooler:take_member 的
%% non_neg_integer guard function_clause、被探针 catch 吞成恒 503
%% 且零日志（LB 无差别摘节点）。fail-fast 拒启，与 drain 校验同款。
-spec validate_probe_budgets() -> ok.
validate_probe_budgets() ->
    Keys = [readyz_take_conn_timeout_ms, readyz_query_timeout_ms],
    lists:foreach(
        fun(Key) ->
            case application:get_env(imboy, Key) of
                undefined ->
                    ok;
                {ok, N} when is_integer(N), N >= 0, N =< 600000 ->
                    ok;
                {ok, Bad} ->
                    logger:error(
                        "[imboy] invalid {imboy, ~p} = ~p: expected an integer "
                        "in 0..600000 (milliseconds). Refusing to start with an "
                        "unusable probe budget.",
                        [Key, Bad]
                    ),
                    erlang:error({invalid_config, Key, Bad})
            end
        end,
        Keys
    ).

%% @doc 强制签名档位（商务版 / 显式 plugin_signature_required=true）下，
%% 必须至少配置一个有效可信公钥，否则启动 fail-fast。
%% 判定与加载全部收敛在 imboy_plugin_signature（与 install 时同一套口径）。
-spec ensure_plugin_signature_config() -> ok.
ensure_plugin_signature_config() ->
    case imboy_plugin_signature:validate_config() of
        ok ->
            ok;
        {error, Reason} ->
            erlang:error({invalid_plugin_signature_config, Reason})
    end.

%% @doc 若开启了 push.enabled = true，则 jpush_app_key/jpush_master_secret 必须配置
-spec ensure_jpush_if_push_enabled() -> ok.
ensure_jpush_if_push_enabled() ->
    case config_ds:env([push, enabled], false) of
        true ->
            ok = imboy_secret_policy:ensure_required_secret(jpush_app_key),
            ok = imboy_secret_policy:ensure_required_secret(jpush_master_secret),
            ok;
        _ ->
            ok
    end.

%% @doc 若开启了 sms.switch = <<"on">>，则平台凭据必须配置
-spec ensure_sms_if_enabled() -> ok.
ensure_sms_if_enabled() ->
    case config_ds:env([sms, switch], <<"off">>) of
        <<"on">> ->
            Platform = config_ds:env([sms, platform], <<>>),
            ensure_sms_platform_credentials(Platform);
        _ ->
            ok
    end.

ensure_sms_platform_credentials(<<"yjsms">>) ->
    ok = imboy_secret_policy:ensure_required_secret(yjsms_account),
    ok = imboy_secret_policy:ensure_required_secret(yjsms_secret),
    ok = imboy_secret_policy:ensure_required_secret(yjsms_url);
ensure_sms_platform_credentials(<<"jsms">>) ->
    ok = imboy_secret_policy:ensure_required_secret(jpush_app_key),
    ok = imboy_secret_policy:ensure_required_secret(jpush_master_secret),
    ok = imboy_secret_policy:ensure_required_secret(jsms_temp_id),
    ok = imboy_secret_policy:ensure_required_secret(jsms_sign_id);
ensure_sms_platform_credentials(_) ->
    %% 未知平台或留空：sms.switch=on 的前提下视为配置错误
    erlang:error({missing_required_config, {sms, platform}}).

%% @doc 同步校验 super_account 密码不是常见弱密码
-spec ensure_super_account_password_not_default() -> ok.
ensure_super_account_password_not_default() ->
    case application:get_env(imboy, super_account) of
        {ok, #{password := Pwd}} ->
            BlockedPasswords = ["123456", "password", "abc54321", ""],
            case lists:member(Pwd, BlockedPasswords) of
                true ->
                    erlang:error(
                        {insecure_super_account_password,
                            "Production super_account password is too weak or is a known default"}
                    );
                false ->
                    ok
            end;
        _ ->
            ok
    end.

%% @doc 生产环境（is_strict_env）禁止 payment_mode = sandbox。
%%
%% payment_sign:sandbox_verify/3 无条件返回 {ok, #{}}，即完全跳过验签；而
%% /api/v1/payment/callback/:gateway 免 JWT。生产上一旦是 sandbox，任何人
%% POST 一条自造回调即可凭空充值。此前该值默认就是 sandbox，且没有任何
%% 启动期检查——"忘了改配置"与"被人套现"之间没有任何护栏。
%%
%% 本函数只在 validate_runtime_config/0 的 strict 分支被调用，
%% 因此 dev/local/test 仍可显式使用 sandbox，不影响开发与测试。
-spec ensure_payment_gateway_config() -> ok.
ensure_payment_gateway_config() ->
    case payment_gateway:enabled() of
        false ->
            ok;
        true ->
            %% 生产环境禁止支付 sandbox 直通（sandbox_verify/3 不做任何验签）
            ok = ensure_payment_mode_safe(),
            %% live 支付模式必须配置至少一个网关的完整凭据
            ok = ensure_payment_live_credentials_if_live(),
            ok
    end.

-spec ensure_payment_mode_safe() -> ok.
ensure_payment_mode_safe() ->
    case application:get_env(imboy, payment_mode, live) of
        sandbox ->
            erlang:error(
                {insecure_payment_mode,
                    "payment_mode=sandbox is not allowed in a strict environment: "
                    "callback signature verification is bypassed entirely, which lets "
                    "anyone forge a payment callback. Set IMBOY_PAYMENT_MODE=live."}
            );
        _ ->
            ok
    end.

%% @doc live 支付模式下，至少一个网关必须配置完整凭据，否则 fail-fast。
%% sandbox 模式直通，无需检查，不影响开发和测试。
-spec ensure_payment_live_credentials_if_live() -> ok.
ensure_payment_live_credentials_if_live() ->
    case application:get_env(imboy, payment_mode, sandbox) of
        live ->
            AlipayOk = payment_gateway_has_credentials(alipay),
            WechatOk = payment_gateway_has_credentials(wechat),
            StripeOk = payment_gateway_has_credentials(stripe),
            case AlipayOk orelse WechatOk orelse StripeOk of
                true ->
                    ok;
                false ->
                    erlang:error(
                        {missing_required_config,
                            "IMBOY_PAYMENT_MODE=live but no payment gateway has complete credentials. "
                            "Configure at least one of: "
                            "IMBOY_ALIPAY_APP_ID+IMBOY_ALIPAY_PRIVATE_KEY+IMBOY_ALIPAY_PUBLIC_KEY, "
                            "IMBOY_WECHAT_MCH_ID+IMBOY_WECHAT_API_V3_KEY+IMBOY_WECHAT_PLATFORM_PUBLIC_KEY, "
                            "IMBOY_STRIPE_SECRET_KEY+IMBOY_STRIPE_WEBHOOK_SECRET"}
                    )
            end;
        _ ->
            ok
    end.

-spec payment_gateway_has_credentials(alipay | wechat | stripe) -> boolean().
payment_gateway_has_credentials(alipay) ->
    not is_blank_cfg(alipay_app_id) andalso
        not is_blank_cfg(alipay_private_key) andalso
        not is_blank_cfg(alipay_public_key);
payment_gateway_has_credentials(wechat) ->
    not is_blank_cfg(wechat_mch_id) andalso
        not is_blank_cfg(wechat_api_v3_key) andalso
        not is_blank_cfg(wechat_platform_public_key);
payment_gateway_has_credentials(stripe) ->
    not is_blank_cfg(stripe_secret_key) andalso
        not is_blank_cfg(stripe_webhook_secret).

-spec is_blank_cfg(atom()) -> boolean().
is_blank_cfg(Key) ->
    case application:get_env(imboy, Key, <<>>) of
        <<>> -> true;
        "" -> true;
        undefined -> true;
        _ -> false
    end.

%% @doc 生产环境要求 api_auth_switch 显式设置为 <<"on">>
-spec ensure_api_auth_switch_on() -> ok.
ensure_api_auth_switch_on() ->
    case config_ds:env(api_auth_switch, <<"off">>) of
        <<"on">> ->
            ok;
        _ ->
            erlang:error(
                {insecure_config,
                    "Production requires api_auth_switch = <<\"on\">>. "
                    "Set {api_auth_switch, <<\"on\">>} in sys.config or "
                    "export IMBOY_API_AUTH_SWITCH=on"}
            )
    end.
