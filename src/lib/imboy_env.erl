-module(imboy_env).

%%%
% 环境变量覆盖模块
%
% 启动时从操作系统环境变量读取敏感配置，覆盖 sys.config 中的值。
% 这样生产环境只需设置环境变量即可，无需修改配置文件。
%
% 环境变量命名规范: IMBOY_<KEY>
%   IMBOY_JWT_KEY          -> {imboy, jwt_key}
%   IMBOY_POSTGRE_AES_KEY  -> {imboy, postgre_aes_key}
%   IMBOY_POSTGRE_AES_KEY_OLD -> {imboy, postgre_aes_key_old} (Bot 轮换只读窗)
%   IMBOY_ADM_COOKIE_SECRET -> {imboy, adm_cookie_secret}
%   IMBOY_BASE_URL         -> {imboy, base_url}  (e.g. https://api.example.com)
%   IMBOY_WS_URL           -> {imboy, ws_url}    (e.g. wss://api.example.com/ws)
%   IMBOY_PG_HOST          -> pg_conf 中的 host
%   IMBOY_PG_PASSWORD      -> pg_conf 中的 password
%   IMBOY_PG_DATABASE / IMBOY_PG_DB -> pg_conf 中的 database（两者均接受）
%   IMBOY_PG_PORT          -> pg_conf 中的 port
%   IMBOY_PG_USERNAME / IMBOY_PG_USER -> pg_conf 中的 username（两者均接受）
%   IMBOY_SMTP_USERNAME    -> smtp_option 中的 username
%   IMBOY_SMTP_PASSWORD    -> smtp_option 中的 password
%   IMBOY_SMTP_RELAY / PORT / SSL / FROM -> smtp_option 对应字段
%   IMBOY_API_AUTH_SWITCH  -> {imboy, api_auth_switch}
%   IMBOY_PASSWORD_SALT    -> {imboy, password_salt}
%   IMBOY_JPUSH_APP_KEY    -> {imboy, jpush_app_key}
%   IMBOY_JPUSH_MASTER_SECRET -> {imboy, jpush_master_secret}
%   IMBOY_YJSMS_ACCOUNT    -> {imboy, yjsms_account}
%   IMBOY_YJSMS_SECRET     -> {imboy, yjsms_secret}
%   IMBOY_SMS_SWITCH / IMBOY_SMS_PLATFORM -> {imboy, sms} 中的 switch/platform
%   IMBOY_YJSMS_URL / IMBOY_JSMS_TEMP_ID / IMBOY_JSMS_SIGN_ID -> 对应短信配置
%   IMBOY_SOLIDIFIED_KEY   -> {imboy, solidified_key}      (32 字节)
%   IMBOY_SOLIDIFIED_KEY_IV -> {imboy, solidified_key_iv}  (16 字节)
%   IMBOY_LOGIN_RSA_PUB_KEY_FILE  -> {imboy, login_rsa_pub_key_file}
%   IMBOY_LOGIN_RSA_PRIV_KEY_FILE -> {imboy, login_rsa_priv_key_file}
%   IMBOY_JVERIFICATION_RSA_PRIV_KEY_FILE -> {imboy, jverification_rsa_priv_key_file}
%   IMBOY_GARAGE_ENDPOINT  -> garage.endpoint  (服务端内网 S3 地址, e.g. http://garage:3900)
%   IMBOY_GARAGE_PUBLIC_ENDPOINT -> garage.public_endpoint
%                              (presign/客户端直传公网地址, e.g. https://api.example.com/s3;
%                               未设置时 elib_oss:public_endpoint/0 回落 endpoint)
%   IMBOY_GARAGE_PUBLIC_BASE_URL -> garage.public_base_url (匿名公开资源的 Website 地址)
%   IMBOY_GARAGE_BUCKET    -> garage.bucket
%   IMBOY_GARAGE_ACCESS_KEY -> garage.access_key
%   IMBOY_GARAGE_SECRET_KEY -> garage.secret_key
%   IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE -> {imboy, attachment_storage_registry}
%                              (true 且 registry 无根时，按覆盖后的 garage 配置登记
%                               garage-primary-private / garage-primary-public 两个根)
%   IMBOY_TALK_RECORD_JOB_WORKER_ENABLED -> {imboy, talk_record_job_worker_enabled}
%                              (true | false；面聊记录装配 / AI / 清理重试作业的消费开关，
%                               未配置即关闭——录完的记录停在 assembling)
%   IMBOY_WECHAT_MCH_ID / IMBOY_WECHAT_APP_ID / IMBOY_WECHAT_API_V3_KEY
%   IMBOY_WECHAT_CERT_SERIAL / IMBOY_WECHAT_PRIVATE_KEY / IMBOY_WECHAT_PLATFORM_PUBLIC_KEY
%   IMBOY_ALIPAY_APP_ID / IMBOY_ALIPAY_PRIVATE_KEY / IMBOY_ALIPAY_PUBLIC_KEY
%   IMBOY_STRIPE_SECRET_KEY / IMBOY_STRIPE_WEBHOOK_SECRET
%   IMBOY_PAYMENT_MODE     -> {imboy, payment_mode}  (sandbox | live)
%   IMBOY_AUTO_MIGRATE     -> {imboy, auto_migrate}  (true | false)
%   IMBOY_CLUSTER_NODES    -> {imboy, cluster_nodes} (JSON node@host 字符串数组；[] 显式单节点)
%   IMBOY_PRODUCT_PROFILE   -> {imboy, product_profile}
%                              (standard | audited | overseas_baseline | phase1_delivery)
%   IMBOY_PRODUCT_EXPERIENCE -> {imboy, product_experience} (chat | workspace)
%                              (体验开关；缺失/非法值 fail-safe 为 chat，只告警不拒启)
%   IMBOY_PLUGIN_ROOT       -> {imboy, plugin_root}  (install Path 受控插件根，SEC-02)
%   IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES -> {imboy, plugin_trusted_public_key_files}
%                              (逗号分隔 32B Ed25519 公钥文件路径；business 强制签名)
%   IMBOY_E2EE_MODE         -> {imboy, capabilities.e2ee_mode}
%                              (disabled | optional | required | compliance)
%   IMBOY_FEATURE_E2EE      -> {imboy, features.e2ee.enabled}
%   IMBOY_TEXTGUARD_MODE    -> {imboy, moderation_detector.mode} (legacy | shadow | rust)
%   IMBOY_FEATURE_CHANNEL   -> {imboy, features.channel.enabled}
%   IMBOY_FEATURE_CHANNEL_ORDER -> {imboy, features.channel_order.enabled}
%   IMBOY_UPTRACE_DSN       -> {imboy, uptrace_dsn}  (Uptrace DSN, e.g.
%                              http://<token>@trace.imboy.pub/1；未设置则遥测关闭)
%   IMBOY_UPTRACE_OTLP_ENDPOINT -> {imboy, uptrace_otlp_endpoint}
%                              (OTLP/HTTP 上报地址，默认 http://127.0.0.1:14318)
%   （CS widget / CORS 面名单的 IMBOY_CS_WIDGET_*、IMBOY_CORS_*_ORIGINS
%    各键由 imboy_env_overrides 装载，文档见该模块头。）
%%%

-export([override_from_env/0]).
%% 单独导出便于 EUnit 在不触发整套 override 的前提下驱动注册表派生。
-export([override_attachment_storage_registry/0]).
%% 单独导出便于 EUnit 直测面聊记录作业 worker 开关的 env 覆盖。
-export([override_talk_record_job_worker/0]).
%% 单独导出便于 EUnit 直测附件删除 worker 开关的 env 覆盖。
-export([override_attachment_delete_worker/0]).
%% 单独导出便于 EUnit 直测 env registry 的 JSON 解析/结构校验。
-export([parse_attachment_registry_json/1]).
%% 单独导出便于 EUnit 直测整数 env 解析（R0 容量参数 IMBOY_MAX_WS_CONNECTIONS）。
-export([parse_integer_env/2]).
-export([current/0, flag_enabled/1]).

-include_lib("kernel/include/logger.hrl").

%% Only the atom true enables a configured switch.
-spec flag_enabled(atom()) -> boolean().
flag_enabled(Key) ->
    application:get_env(imboy, Key) =:= {ok, true}.

%% @doc 返回当前运行环境（binary，已 normalize）。
%% 优先 OS env `IMBOYENV`（部署期覆盖），其次 application env `imboy.env`
%% （sys.config 默认值），最终 <<"prod">>（fail-safe：未设置即视为生产）。
%%
%% 不做缓存：调用点都不在热路径（admin/router/passport），os:getenv 自身
%% 是 ~50ns 量级。如未来出现热点，再迁 persistent_term。
-spec current() -> binary().
current() ->
    case normalize(os:getenv("IMBOYENV")) of
        <<>> ->
            case normalize(application:get_env(imboy, env, undefined)) of
                <<>> -> <<"prod">>;
                Bin -> Bin
            end;
        Bin ->
            Bin
    end.

-spec normalize(term()) -> binary().
normalize(undefined) -> <<>>;
normalize(false) -> <<>>;
normalize(B) when is_binary(B) -> B;
normalize(A) when is_atom(A) -> atom_to_binary(A, utf8);
normalize(L) when is_list(L) -> utf8_binary(L);
normalize(_) -> <<>>.

%% Reject malformed lists rather than allowing a partial conversion tuple to
%% become the configured environment.
-spec utf8_binary(term()) -> binary().
utf8_binary(Value) ->
    case unicode:characters_to_binary(checked_chardata(Value)) of
        Bin when is_binary(Bin) -> Bin;
        _ -> error(invalid_env_encoding)
    end.

-spec checked_chardata(term()) -> unicode:chardata().
checked_chardata(Bin) when is_binary(Bin) -> Bin;
checked_chardata(Data) -> checked_charlist(Data).

-spec checked_charlist(term()) -> unicode:charlist().
checked_charlist(Bin) when is_binary(Bin) -> [Bin];
checked_charlist([]) ->
    [];
checked_charlist([Char | Rest]) when is_integer(Char), Char >= 0, Char =< 16#10FFFF ->
    [Char | checked_charlist(Rest)];
checked_charlist([Head | Rest]) ->
    [checked_chardata(Head) | checked_charlist(Rest)];
checked_charlist(_) ->
    error(invalid_env_encoding).

%% @doc 从环境变量覆盖 application config 中的敏感值。
%% 在 imboy_app:start/2 中 validate_runtime_config() 之前调用。
-spec override_from_env() -> ok.
override_from_env() ->
    %% 简单键值覆盖（binary 类型）
    ok = override_binary_key("IMBOY_JWT_KEY", jwt_key),
    ok = override_binary_key("IMBOY_POSTGRE_AES_KEY", postgre_aes_key),
    ok = override_binary_key("IMBOY_POSTGRE_AES_KEY_OLD", postgre_aes_key_old),
    ok = override_string_key("IMBOY_ADM_COOKIE_SECRET", adm_cookie_secret),

    %% URL 配置覆盖（生产环境必须通过这两个变量消除 sys.config 中的 dev URL）
    ok = override_binary_key("IMBOY_BASE_URL", base_url),
    ok = override_binary_key("IMBOY_AVATAR_EDGE_BASE_URL", avatar_edge_base_url),
    ok = override_binary_key("IMBOY_WIDGET_BASE_URL", widget_base_url),
    ok = override_binary_key("IMBOY_WIDGET_DOMAIN", widget_domain),
    ok = override_binary_key("IMBOY_WS_URL", ws_url),

    %% OpenTelemetry 遥测（Uptrace）：DSN 含项目 token 属敏感凭据，只走 env
    ok = override_binary_key("IMBOY_UPTRACE_DSN", uptrace_dsn),
    ok = override_binary_key("IMBOY_UPTRACE_OTLP_ENDPOINT", uptrace_otlp_endpoint),

    %% 蓝绿部署关闭启动期迁移，切流后由显式 db migrate 统一执行。
    ok = override_boolean_key("IMBOY_AUTO_MIGRATE", auto_migrate),
    ok = override_cluster_nodes(),

    %% R0（P1-1/D1）：单节点 WS 准入上限（整数；解析非法即 {invalid_env,…}
    %% fail-fast，范围校验见 ws_admission:validate_config/0）
    ok = override_integer_key("IMBOY_MAX_WS_CONNECTIONS", max_ws_connections),

    %% 产品销售策略覆盖：容器镜像不携带被忽略的 sys.pro.config，生产入口
    %% 必须通过显式环境变量决定 E2EE、频道和付费频道是否开启。
    ok = override_product_policy(),

    %% 产品体验开关（chat|workspace，双体验 §4.1）：与销售档位语义不同，
    %% 体验开关错误值不构成安全风险，fail-safe 降级 chat 而非拒启。
    ok = override_product_experience(),

    %% PostgreSQL 连接配置覆盖
    ok = override_pg_conf(),

    %% PostgreSQL 超级账户覆盖
    ok = override_super_account(),

    %% SMTP 配置覆盖
    ok = override_smtp(),

    %% 限流上限覆盖：本地/CI 自动化测试需要放宽限流，
    %% 避免每次调整都要重编 release
    ok = override_api_user_rate(),
    %% limiter-v1 C.5：两 HTTP IP scope 已从 {throttle, rates} 迁至
    %% {imboy, limiter_ip_rates}（owner login_attempt_ds）——环境变量名与
    %% 「放宽阈值」语义保留，改写新表；绝不写回 throttle rates（启动校验
    %% 会拒绝混跑）。
    ok = override_limiter_ip_rate("IMBOY_THROTTLE_API_PER_IP", api_per_ip),
    ok = override_limiter_ip_rate("IMBOY_THROTTLE_PASSPORT_PER_IP", passport_per_ip),

    %% 百度千帆 API 配置覆盖
    ok = override_qianfan(),

    %% 受信反向代理白名单（决定是否采信 x-forwarded-for）
    ok = imboy_env_overrides:override_trusted_proxy_ips(),

    %% 新增敏感配置环境变量覆盖
    ok = override_binary_key("IMBOY_API_AUTH_SWITCH", api_auth_switch),
    ok = override_binary_key("IMBOY_PASSWORD_SALT", password_salt),
    ok = override_binary_key("IMBOY_HASHIDS_SALT", hashids_salt),
    ok = override_binary_key("IMBOY_JPUSH_APP_KEY", jpush_app_key),
    ok = override_binary_key("IMBOY_JPUSH_MASTER_SECRET", jpush_master_secret),
    ok = override_binary_key("IMBOY_YJSMS_ACCOUNT", yjsms_account),
    ok = override_binary_key("IMBOY_YJSMS_SECRET", yjsms_secret),
    ok = override_binary_key("IMBOY_YJSMS_URL", yjsms_url),
    ok = override_binary_key("IMBOY_JSMS_TEMP_ID", jsms_temp_id),
    ok = override_binary_key("IMBOY_JSMS_SIGN_ID", jsms_sign_id),
    ok = override_sms(),

    %% solidified_key / iv 必须是固定长度二进制（32 / 16）；用 binary 接收
    ok = override_binary_key("IMBOY_SOLIDIFIED_KEY", solidified_key),
    ok = override_binary_key("IMBOY_SOLIDIFIED_KEY_IV", solidified_key_iv),

    %% RSA 密钥文件路径（string，不是 binary）
    ok = override_string_key("IMBOY_LOGIN_RSA_PUB_KEY_FILE", login_rsa_pub_key_file),
    ok = override_string_key("IMBOY_LOGIN_RSA_PRIV_KEY_FILE", login_rsa_priv_key_file),
    ok = override_string_key(
        "IMBOY_JVERIFICATION_RSA_PRIV_KEY_FILE", jverification_rsa_priv_key_file
    ),

    %% 万能验证码（仅开发/测试环境；生产环境不设置此变量）
    ok = override_binary_key("IMBOY_VERIFICATION_MASTER_CODE", verification_master_code),

    %% Garage S3 对象存储凭证
    ok = override_garage(),

    %% 附件存储注册表（优先级：显式 env > sys.config 显式 > FROM_GARAGE 派生）
    ok = override_attachment_registry_env(),

    %% 附件存储注册表：容器部署无 sys.config 可写，按已覆盖的 garage 配置显式登记根
    ok = override_attachment_storage_registry(),

    %% 面聊记录后台作业 worker：装配 / AI / 清理重试作业的消费开关（缺省关闭）
    ok = override_talk_record_job_worker(),

    %% 附件删除 worker：delete_intent 附件字节的物理删除开关（缺省关闭，显式开启）
    ok = override_attachment_delete_worker(),

    %% LiveKit SFU 凭证与信令地址
    ok = override_livekit(),

    %% 支付网关凭据（微信/支付宝/Stripe）+ 运行模式
    ok = override_payment(),

    %% A-28：动态插件生命周期写操作总开关（默认关）
    ok = override_plugin_lifecycle_enabled(),

    %% SEC-02：受控插件根和可信签名公钥，审计预设强制验签。
    ok = override_plugin_root(),
    ok = override_plugin_trusted_key_files(),

    %% BE-W01 A01：CS widget 接入装配的环境变量覆盖（对照
    %% config/sys.config.example 的 cs_widget_* 键名）。secret 类键支持
    %% IMBOY_CS_WIDGET_SUBJECT_KEY_FILE / IMBOY_CS_WIDGET_IDENTITY_KEYS_FILE
    %% 文件变体：读文件内容为值，文件权限必须 0600，双源同给 fail-closed。
    ok = imboy_env_overrides:override_cs_widget(),

    %% BE-W01：CORS 三面 origin 名单（widget 应用 origin / admin origin），
    %% 逗号分隔；消费方 cors_middleware 按 API 面精确校验。
    ok = imboy_env_overrides:override_cors_face_origins(),

    %% TSID V10：节点布局与有界等待/时钟漂移参数；无磁盘状态或 fence。
    %% 全非敏感；非法值 fail-closed 拒绝启动。
    ok = imboy_env_overrides:override_tsid(),
    ok = imboy_login_test_config:load(),

    ok.

%% ===================================================================
%% Internal
%% ===================================================================

%% @doc 覆盖产品档位、E2EE 强度和销售版核心功能开关。
%% 所有非空非法值都 fail-fast，避免拼写错误静默降级成不安全策略。
-spec override_product_policy() -> ok.
override_product_policy() ->
    ok = override_product_profile(),
    ok = override_e2ee_mode(),
    ok = override_textguard_mode(),
    ok = override_feature_switch("IMBOY_FEATURE_E2EE", e2ee),
    ok = override_feature_switch("IMBOY_FEATURE_CHANNEL", channel),
    ok = override_feature_switch("IMBOY_FEATURE_CHANNEL_ORDER", channel_order),
    ok.

-spec override_product_profile() -> ok.
override_product_profile() ->
    case os:getenv("IMBOY_PRODUCT_PROFILE") of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            Profile = string:trim(string:lowercase(Value)),
            case imboy_policy_normalize:normalize_profile_input(Profile) of
                {ok, Preset} -> application:set_env(imboy, product_profile, Preset);
                error -> erlang:error({invalid_env, "IMBOY_PRODUCT_PROFILE", Profile})
            end,
            ok;
        _ ->
            ok
    end.

-spec override_e2ee_mode() -> ok.
override_e2ee_mode() ->
    case os:getenv("IMBOY_E2EE_MODE") of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            Mode =
                case string:trim(string:lowercase(Value)) of
                    "disabled" -> disabled;
                    "optional" -> optional;
                    "required" -> required;
                    "compliance" -> compliance;
                    Other -> erlang:error({invalid_env, "IMBOY_E2EE_MODE", Other})
                end,
            Current =
                case application:get_env(imboy, capabilities, #{}) of
                    M when is_map(M) -> M;
                    _ -> #{}
                end,
            %% Switching feature availability off does not revoke an explicit
            %% configured requirement. A deliberate policy downgrade needs a
            %% separately authorized configuration change, not a boot default.
            EffectiveMode =
                case {maps:get(e2ee_mode, Current, undefined), Mode} of
                    {compliance, _} -> compliance;
                    {required, disabled} -> required;
                    {required, optional} -> required;
                    {_, _} -> Mode
                end,
            application:set_env(imboy, capabilities, Current#{e2ee_mode => EffectiveMode}),
            ok;
        _ ->
            ok
    end.

-spec override_textguard_mode() -> ok.
override_textguard_mode() ->
    case os:getenv("IMBOY_TEXTGUARD_MODE") of
        false -> ok;
        "" -> ok;
        Value ->
            Mode =
                case string:trim(string:lowercase(Value)) of
                    "legacy" -> legacy;
                    "shadow" -> shadow;
                    "rust" -> rust;
                    Other -> erlang:error({invalid_env, "IMBOY_TEXTGUARD_MODE", Other})
                end,
            Config = application:get_env(imboy, moderation_detector, []),
            true = is_list(Config),
            application:set_env(imboy, moderation_detector, lists:keystore(mode, 1, Config, {mode, Mode}))
    end.

-spec override_feature_switch(string(), atom()) -> ok.
override_feature_switch(EnvVar, FeatureName) ->
    case os:getenv(EnvVar) of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            Enabled = parse_feature_boolean(EnvVar, Value),
            Current =
                case application:get_env(imboy, features, #{}) of
                    M when is_map(M) -> M;
                    _ -> #{}
                end,
            application:set_env(
                imboy,
                features,
                Current#{FeatureName => #{enabled => Enabled}}
            ),
            ok;
        _ ->
            ok
    end.

-spec override_boolean_key(string(), atom()) -> ok.
override_boolean_key(EnvVar, AppKey) ->
    case os:getenv(EnvVar) of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            application:set_env(imboy, AppKey, parse_feature_boolean(EnvVar, Value)),
            ok;
        _ ->
            ok
    end.

%% 缺失/空值保留部署配置；只有显式 JSON [] 才清除配置中的对等节点。
%% Preserve configured clusters unless the deployment explicitly overrides them.
-spec override_cluster_nodes() -> ok.
override_cluster_nodes() ->
    case os:getenv("IMBOY_CLUSTER_NODES") of
        Raw when is_list(Raw), length(Raw) > 0 ->
            Nodes =
                try
                    Names = json:decode(utf8_binary(Raw)),
                    true = is_list(Names),
                    [parse_cluster_node(Name) || Name <- Names]
                catch
                    _:_ -> erlang:error({invalid_env, "IMBOY_CLUSTER_NODES", Raw})
                end,
            application:set_env(imboy, cluster_nodes, Nodes);
        _ ->
            ok
    end.

parse_cluster_node(Name) when is_binary(Name), byte_size(Name) =< 255 ->
    match = re:run(Name, <<"^[^@[:space:][:cntrl:]]+@[^@[:space:][:cntrl:]]+$">>, [{capture, none}]),
    binary_to_atom(Name, utf8);
parse_cluster_node(_) ->
    error(invalid_cluster_node).

-spec parse_feature_boolean(string(), string()) -> boolean().
parse_feature_boolean(EnvVar, Value) ->
    case string:trim(string:lowercase(Value)) of
        "true" -> true;
        "1" -> true;
        "false" -> false;
        "0" -> false;
        Other -> erlang:error({invalid_env, EnvVar, Other})
    end.

%% @doc 覆盖整数类型的 app env key（R0 容量参数）。空/未设置跳过；
%% 非法值 fail-fast 抛 {invalid_env, EnvVar, Value} 拒启——不允许静默
%% 回退默认值（属主约束："不允许非法值静默回退到无限制"）。
-spec override_integer_key(string(), atom()) -> ok.
override_integer_key(EnvVar, AppKey) ->
    case os:getenv(EnvVar) of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            application:set_env(imboy, AppKey, parse_integer_env(EnvVar, Value)),
            ok;
        _ ->
            ok
    end.

-spec parse_integer_env(string(), string()) -> integer().
parse_integer_env(EnvVar, Value) ->
    Trimmed = string:trim(Value),
    case string:to_integer(Trimmed) of
        {N, []} when is_integer(N) ->
            N;
        _ ->
            erlang:error({invalid_env, EnvVar, Trimmed})
    end.

%% An explicit positive override is the only reason to change the worker
%% already started by throttle from sys.config. Ordinary startup still checks
%% that loaded policy and worker agree.
override_api_user_rate() ->
    case positive_rate_env("IMBOY_THROTTLE_API_PER_USER") of
        unset -> ok;
        {ok, Limit} -> imboy_rate_limit:apply_api_user_override(Limit)
    end.

%% The two IP scopes remain owned by login_attempt_ds; retain their periods.
-spec override_limiter_ip_rate(string(), passport_per_ip | api_per_ip) -> ok.
override_limiter_ip_rate(EnvVar, Scope) ->
    case positive_rate_env(EnvVar) of
        unset ->
            ok;
        {ok, Limit} ->
            Rates0 = application:get_env(imboy, limiter_ip_rates, default_limiter_ip_rates()),
            {_, Period} = maps:get(Scope, Rates0, {Limit, 60000}),
            application:set_env(imboy, limiter_ip_rates, Rates0#{Scope => {Limit, Period}})
    end.

positive_rate_env(EnvVar) ->
    case os:getenv(EnvVar) of
        false ->
            unset;
        "" ->
            unset;
        Value ->
            case parse_integer_env(EnvVar, Value) of
                Limit when Limit > 0 -> {ok, Limit};
                _ -> erlang:error({invalid_env, EnvVar, Value})
            end
    end.

%% @doc limiter_ip_rates 代码级默认（与 login_attempt_state:?IP_RATES_DEFAULT
%% 及 config/sys.config.example 声明一致；仅当 env 完全缺失时兜底）。
-spec default_limiter_ip_rates() ->
    #{passport_per_ip => {100, 60000}, api_per_ip => {60, 60000}, oidc_request => {100, 3600000}}.
default_limiter_ip_rates() ->
    #{passport_per_ip => {100, 60000}, api_per_ip => {60, 60000}, oidc_request => {100, 3600000}}.

%% @doc 覆盖 binary 类型的简单 app env key
-spec override_binary_key(string(), atom()) -> ok.
override_binary_key(EnvVar, AppKey) ->
    case os:getenv(EnvVar) of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            BinVal = unicode:characters_to_binary(Value),
            application:set_env(imboy, AppKey, BinVal),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖 string (list) 类型的 app env key
-spec override_string_key(string(), atom()) -> ok.
override_string_key(EnvVar, AppKey) ->
    case os:getenv(EnvVar) of
        false ->
            ok;
        Value when is_list(Value), length(Value) > 0 ->
            application:set_env(imboy, AppKey, Value),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖 pg_conf 中的连接参数
-spec override_pg_conf() -> ok.
override_pg_conf() ->
    case application:get_env(imboy, pg_conf) of
        {ok, PgConf} when is_map(PgConf) ->
            #{start_mfa := {Mod, Fun, [ConnOpts]}} = PgConf,
            NewConnOpts = override_pg_conn_opts(ConnOpts),
            NewPgConf = PgConf#{start_mfa := {Mod, Fun, [NewConnOpts]}},
            application:set_env(imboy, pg_conf, NewPgConf),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖 super_account 中的连接参数
-spec override_super_account() -> ok.
override_super_account() ->
    case application:get_env(imboy, super_account) of
        {ok, Account} when is_map(Account) ->
            NewAccount = override_pg_conn_opts(Account),
            application:set_env(imboy, super_account, NewAccount),
            ok;
        _ ->
            ok
    end.

%% @doc 从环境变量覆盖 PG 连接选项 map
%% 支持两套命名（IMBOY_PG_USERNAME / IMBOY_PG_USER，IMBOY_PG_DATABASE / IMBOY_PG_DB）
%% 以兼容 docker-compose.prod.yml 的短名称风格
-spec override_pg_conn_opts(map()) -> map().
override_pg_conn_opts(Opts) ->
    Opts1 = maybe_override_map(Opts, host, "IMBOY_PG_HOST", fun(V) -> V end),
    Opts2 = maybe_override_map_fallback(Opts1, username, "IMBOY_PG_USERNAME", "IMBOY_PG_USER", fun(
        V
    ) ->
        V
    end),
    Opts3 = maybe_override_map(Opts2, password, "IMBOY_PG_PASSWORD", fun(V) -> V end),
    Opts4 = maybe_override_map_fallback(Opts3, database, "IMBOY_PG_DATABASE", "IMBOY_PG_DB", fun(V) ->
        V
    end),
    maybe_override_map(Opts4, port, "IMBOY_PG_PORT", fun list_to_integer/1).

%% @doc 覆盖 SMTP 配置
-spec override_smtp() -> ok.
override_smtp() ->
    case application:get_env(imboy, smtp_option) of
        {ok, SmtpOpts} when is_list(SmtpOpts) ->
            NewOpts1 = maybe_override_proplist(SmtpOpts, username, "IMBOY_SMTP_USERNAME"),
            NewOpts2 = maybe_override_proplist(NewOpts1, password, "IMBOY_SMTP_PASSWORD"),
            NewOpts3 = maybe_override_proplist(NewOpts2, relay, "IMBOY_SMTP_RELAY"),
            NewOpts4 = maybe_override_proplist_int(NewOpts3, port, "IMBOY_SMTP_PORT"),
            NewOpts5 = maybe_override_proplist_bool(NewOpts4, ssl, "IMBOY_SMTP_SSL"),
            NewOpts6 = maybe_override_proplist(NewOpts5, from, "IMBOY_SMTP_FROM"),
            application:set_env(imboy, smtp_option, NewOpts6),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖短信总开关与服务商；具体凭据使用顶层 IMBOY_* 配置。
-spec override_sms() -> ok.
override_sms() ->
    case application:get_env(imboy, sms) of
        {ok, SmsOpts} when is_list(SmsOpts) ->
            NewOpts1 = maybe_override_proplist_binary(SmsOpts, switch, "IMBOY_SMS_SWITCH"),
            NewOpts2 = maybe_override_proplist_binary(NewOpts1, platform, "IMBOY_SMS_PLATFORM"),
            application:set_env(imboy, sms, NewOpts2),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖 Garage S3 配置
%% endpoint 为服务端内网调用地址；public_endpoint 为客户端可达的 presign
%% 地址（经 nginx 反代的部署形态必配，见 elib_oss:public_endpoint/0）。
-spec override_garage() -> ok.
override_garage() ->
    case application:get_env(imboy, garage) of
        {ok, Cfg} when is_map(Cfg) ->
            Cfg1 = maybe_override_map(Cfg, endpoint, "IMBOY_GARAGE_ENDPOINT", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg2 = maybe_override_map(Cfg1, public_endpoint, "IMBOY_GARAGE_PUBLIC_ENDPOINT", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg3 = maybe_override_map(Cfg2, bucket, "IMBOY_GARAGE_BUCKET", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg4 = maybe_override_map(Cfg3, public_bucket, "IMBOY_GARAGE_PUBLIC_BUCKET", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg5 = maybe_override_map(Cfg4, access_key, "IMBOY_GARAGE_ACCESS_KEY", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg6 = maybe_override_map(Cfg5, secret_key, "IMBOY_GARAGE_SECRET_KEY", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg7 = maybe_override_map(Cfg6, public_base_url, "IMBOY_GARAGE_PUBLIC_BASE_URL", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            application:set_env(imboy, garage, Cfg7),
            ok;
        _ ->
            ok
    end.

%% @doc 附件存储注册表的 env 显式覆盖（registry 最高优先级来源）。
%% IMBOY_ATTACHMENT_REGISTRY 是完整 registry JSON（sys.config 显式形态的等价
%% 物）：配置脱离 release（sys.config 随发版被覆盖是 prod 2026-10-20 上传
%% 全量 503 的机制性根因）。优先级：本覆盖 > sys.config 显式 > FROM_GARAGE
%% 派生（派生仅在 roots 为空时生效，本覆盖先执行且非空，天然让位）。
%% 给了但非法（JSON 坏/结构缺项/值非 binary）→ erlang:error 拒启：显式声明
%% 出错必须在启动时暴露，不静默回落。
-spec override_attachment_registry_env() -> ok.
override_attachment_registry_env() ->
    case os:getenv("IMBOY_ATTACHMENT_REGISTRY") of
        Raw when is_list(Raw), length(Raw) > 0 ->
            case parse_attachment_registry_json(Raw) of
                {ok, Registry} ->
                    application:set_env(imboy, attachment_storage_registry, Registry),
                    ok;
                {error, Reason} ->
                    logger:error(
                        "[imboy] IMBOY_ATTACHMENT_REGISTRY invalid (~p): expected "
                        "JSON like {\"version\":1,\"roots\":{\"<id>\":{\"driver\":"
                        "\"garage\",\"namespace\":\"<id>\",\"endpoint\":\"http://..."
                        "\",\"container\":\"<bucket>\"}},\"upload_namespaces\":{}}. "
                        "Fix the env var; refusing to start with a broken explicit "
                        "registry.",
                        [Reason]
                    ),
                    erlang:error({invalid_attachment_registry_env, Reason})
            end;
        _ ->
            ok
    end.

%% JSON（全 binary key/value）→ registry 内部形态（version/roots/
%% upload_namespaces 顶层 atom key；根字段 driver/namespace/endpoint/
%% container atom key、binary 值；根 id 与 scope 映射 key 保持 binary）。
%% 校验口径：仅接受 garage driver（disk 根仅存在于遗留 sys.config 形态）；
%% upload_namespaces 的值必须指向已有根的 namespace（引用完整性）。
-spec parse_attachment_registry_json(string() | binary()) ->
    {ok, map()} | {error, term()}.
parse_attachment_registry_json(Raw) ->
    %% OTP 28 原生 json（与 product_terminology 同口径；独立 escript 场景
    %% 也可解析，不依赖 jsone 在 code path）
    try json:decode(utf8_binary(Raw)) of
        Decoded when is_map(Decoded) ->
            convert_registry(Decoded);
        Other ->
            {error, {bad_shape, Other}}
    catch
        _:_ -> {error, bad_json}
    end.

convert_registry(#{<<"version">> := 1, <<"roots">> := Roots} = Decoded) when
    is_map(Roots), map_size(Roots) > 0
->
    case convert_registry_roots(maps:to_list(Roots), #{}) of
        {ok, RootMap} ->
            convert_registry_namespaces(maps:get(<<"upload_namespaces">>, Decoded, #{}), RootMap);
        {error, _} = Err ->
            Err
    end;
convert_registry(#{<<"version">> := 1, <<"roots">> := Roots}) when is_map(Roots) ->
    {error, empty_roots};
convert_registry(#{<<"version">> := V}) ->
    {error, {unsupported_version, V}};
convert_registry(Other) ->
    {error, {bad_shape, Other}}.

convert_registry_roots([], Acc) ->
    {ok, Acc};
convert_registry_roots([{Id, Root} | Rest], Acc) when
    is_binary(Id), Id =/= <<>>, is_map(Root)
->
    case root_fields(Root) of
        {ok, Rec} -> convert_registry_roots(Rest, Acc#{Id => Rec});
        {error, R} -> {error, {root_invalid, Id, R}}
    end;
convert_registry_roots([{Id, _} | _], _) ->
    {error, {root_id_not_binary, Id}}.

root_fields(Root) ->
    Req = [<<"driver">>, <<"namespace">>, <<"endpoint">>, <<"container">>],
    case [K || K <- Req, not is_binary(maps:get(K, Root, undefined))] of
        [] ->
            Driver = maps:get(<<"driver">>, Root),
            Ns = maps:get(<<"namespace">>, Root),
            Ep = maps:get(<<"endpoint">>, Root),
            C = maps:get(<<"container">>, Root),
            Empty = [F || F <- [Ns, Ep, C], F =:= <<>>],
            case {Driver, Empty} of
                {<<"garage">>, []} ->
                    {ok, #{driver => Driver, namespace => Ns, endpoint => Ep, container => C}};
                {<<"garage">>, _} ->
                    {error, empty_field};
                _ ->
                    {error, {unsupported_driver, Driver}}
            end;
        Missing ->
            {error, {missing_fields, Missing}}
    end.

convert_registry_namespaces(NSRaw, RootMap) when is_map(NSRaw) ->
    ValidNs = [Ns || #{namespace := Ns} <- maps:values(RootMap)],
    case check_namespace_refs(maps:to_list(NSRaw), ValidNs) of
        ok -> {ok, #{version => 1, roots => RootMap, upload_namespaces => NSRaw}};
        {error, _} = Err -> Err
    end;
convert_registry_namespaces(NSRaw, _) ->
    {error, {upload_namespaces_not_map, NSRaw}}.

check_namespace_refs([], _) ->
    ok;
check_namespace_refs([{Scope, Ns} | Rest], ValidNs) when
    is_binary(Scope), Scope =/= <<>>, is_binary(Ns)
->
    case lists:member(Ns, ValidNs) of
        true -> check_namespace_refs(Rest, ValidNs);
        false -> {error, {namespace_not_in_roots, Scope, Ns}}
    end;
check_namespace_refs([{Scope, Ns} | _], _) ->
    {error, {entry_invalid, Scope, Ns}}.

%% @doc 附件存储注册表的 env 显式登记（单 Garage 部署形态）。
%% registry 是 fail-closed：roots 为空则拒绝签发上传能力（presign 503
%% upload_root_unavailable）。容器镜像的 sys.config 来自 sys.config.example
%% （roots => #{}），garage 又被 IMBOY_GARAGE_* 覆盖，静态样例根无法匹配运行时
%% endpoint——因此允许运维用 IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE=true 声明
%% 「以覆盖后的 garage 配置登记两个确定性根」：
%%   garage-primary-private -> garage.bucket
%%   garage-primary-public  -> garage.public_bucket（配置了且不同于 bucket 才登记）
%% 仅在 registry 缺失或 roots 为空时生效，显式写好的 registry 永不被覆盖。
%% namespace 是“曾使用即永不复用”的位置标识：日后更换 Garage endpoint/bucket
%% 必须改为显式 registry（新增根/别名），不能继续依赖派生。
-spec override_attachment_storage_registry() -> ok.
override_attachment_storage_registry() ->
    EnvVar = "IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE",
    case os:getenv(EnvVar) of
        Value when is_list(Value), length(Value) > 0 ->
            case parse_feature_boolean(EnvVar, Value) of
                true -> derive_attachment_registry_from_garage();
                false -> ok
            end;
        _ ->
            ok
    end.

%% @doc 面聊记录后台作业 worker 开关（{imboy, talk_record_job_worker_enabled}）。
%% worker 缺省关闭（dev/test 惯例，测试经 run_once 直驱）：关闭时 talk_record_job
%% 队列里的装配 / AI / 清理重试作业不会被消费，录完的记录停在 assembling、
%% 删除后的存储清理不推进。容器部署无 sys.config 可写，经本变量开启；
%% 缺失保留部署配置，非法值 fail-fast（对齐其余布尔覆盖）。
-spec override_talk_record_job_worker() -> ok.
override_talk_record_job_worker() ->
    override_boolean_key(
        "IMBOY_TALK_RECORD_JOB_WORKER_ENABLED", talk_record_job_worker_enabled
    ).

%% @doc 附件删除 worker 开关（{imboy, attachment_delete_worker_enabled}）。
%% 缺省关闭：关闭时 delete_intent 附件的字节不会被物理删除，删除记录后的
%% 存储清理（面聊记录音频、聊天附件）一直停在 pending。开启即不可逆地删字节；
%% 生产部署模板缺省开启（dev/test 档保持关闭），容器部署无 sys.config 可写，
%% 经本变量覆盖；缺失保留部署配置，非法值 fail-fast（对齐其余布尔覆盖）。
-spec override_attachment_delete_worker() -> ok.
override_attachment_delete_worker() ->
    override_boolean_key(
        "IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED", attachment_delete_worker_enabled
    ).

-spec derive_attachment_registry_from_garage() -> ok.
derive_attachment_registry_from_garage() ->
    Registry = application:get_env(imboy, attachment_storage_registry, #{}),
    Garage = application:get_env(imboy, garage, #{}),
    Endpoint = maps:get(endpoint, Garage, <<>>),
    Bucket = maps:get(bucket, Garage, <<>>),
    PublicBucket = maps:get(public_bucket, Garage, <<>>),
    HasRoots = maps:size(maps:get(roots, Registry, #{})) > 0,
    %% 三个值必须已是 binary：选根时与 elib_oss:endpoint/0 比对的是 binary，
    %% `{env, Var}` 占位等未解析形态若被派生成根，会永远匹配不上却让 roots 非空、
    %% 把启动告警吞掉——那正是 F13 要消灭的“无提示失败”。
    Usable =
        is_binary(Endpoint) andalso Endpoint =/= <<>> andalso
            is_binary(Bucket) andalso Bucket =/= <<>> andalso
            is_binary(PublicBucket),
    case HasRoots orelse not Usable of
        true ->
            ok;
        false ->
            Roots0 = #{
                <<"garage-primary-private">> =>
                    garage_root(Endpoint, <<"garage-primary-private">>, Bucket)
            },
            Roots =
                case PublicBucket =/= <<>> andalso PublicBucket =/= Bucket of
                    true ->
                        Roots0#{
                            <<"garage-primary-public">> =>
                                garage_root(Endpoint, <<"garage-primary-public">>, PublicBucket)
                        };
                    false ->
                        ?LOG_WARNING(
                            "[imboy] attachment registry derived with the private root only: "
                            "garage.public_bucket is missing or equals bucket (~p); "
                            "scope=public uploads will be rejected with 503 upload_root_unavailable",
                            [PublicBucket]
                        ),
                        Roots0
                end,
            application:set_env(imboy, attachment_storage_registry, Registry#{
                version => 1,
                roots => Roots,
                upload_namespaces => maps:get(upload_namespaces, Registry, #{})
            }),
            ok
    end.

garage_root(Endpoint, Namespace, Container) ->
    #{driver => <<"garage">>, namespace => Namespace, endpoint => Endpoint, container => Container}.

%% @doc 覆盖 LiveKit SFU 配置
%% Override LiveKit SFU config (ws_url / api_key / api_secret)
-spec override_livekit() -> ok.
override_livekit() ->
    case application:get_env(imboy, livekit) of
        {ok, Cfg} when is_map(Cfg) ->
            Cfg1 = maybe_override_map(Cfg, ws_url, "IMBOY_LIVEKIT_WS_URL", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg2 = maybe_override_map(Cfg1, api_key, "IMBOY_LIVEKIT_API_KEY", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            Cfg3 = maybe_override_map(Cfg2, api_secret, "IMBOY_LIVEKIT_API_SECRET", fun(V) ->
                unicode:characters_to_binary(V)
            end),
            application:set_env(imboy, livekit, Cfg3),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖支付网关凭据（binary 类型）+ 运行模式
%% 凭据严禁写 sys.config，一律走 IMBOY_* 环境变量注入。
%% 私钥(PEM)可含多行，shell 用引号传入即可。
-spec override_payment() -> ok.
override_payment() ->
    %% 微信支付 APIv3
    ok = override_binary_key("IMBOY_WECHAT_MCH_ID", wechat_mch_id),
    ok = override_binary_key("IMBOY_WECHAT_APP_ID", wechat_app_id),
    ok = override_binary_key("IMBOY_WECHAT_API_V3_KEY", wechat_api_v3_key),
    ok = override_binary_key("IMBOY_WECHAT_CERT_SERIAL", wechat_cert_serial),
    ok = override_binary_key("IMBOY_WECHAT_PRIVATE_KEY", wechat_private_key),
    ok = override_binary_key("IMBOY_WECHAT_PLATFORM_PUBLIC_KEY", wechat_platform_public_key),
    ok = override_binary_key("IMBOY_WECHAT_NOTIFY_URL", wechat_notify_url),
    %% 支付宝
    ok = override_binary_key("IMBOY_ALIPAY_APP_ID", alipay_app_id),
    ok = override_binary_key("IMBOY_ALIPAY_PRIVATE_KEY", alipay_private_key),
    ok = override_binary_key("IMBOY_ALIPAY_PUBLIC_KEY", alipay_public_key),
    ok = override_binary_key("IMBOY_ALIPAY_NOTIFY_URL", alipay_notify_url),
    %% 支付宝证书模式 SN（登录/支付证书加签方式；由证书 PEM 算好后注入，见 alipay_openapi:cert_sn/1）
    ok = override_binary_key("IMBOY_ALIPAY_APP_CERT_SN", alipay_app_cert_sn),
    ok = override_binary_key("IMBOY_ALIPAY_ROOT_CERT_SN", alipay_root_cert_sn),
    %% 支付宝商户 PID（2088 开头，authinfo 签名串用）
    ok = override_binary_key("IMBOY_ALIPAY_PID", alipay_pid),
    %% 支付宝接口内容加密密钥（控制台 AES 设置，base64；空则明文）
    ok = override_binary_key("IMBOY_ALIPAY_AES_KEY", alipay_aes_key),
    %% Stripe
    ok = override_binary_key("IMBOY_STRIPE_SECRET_KEY", stripe_secret_key),
    ok = override_binary_key("IMBOY_STRIPE_WEBHOOK_SECRET", stripe_webhook_secret),
    %% 网关运行模式：sandbox（默认）| live
    ok = imboy_env_overrides:override_payment_mode(),
    ok = imboy_env_overrides:override_payment_gateway_enabled(),
    ok.

%% @doc 覆盖动态插件生命周期写操作总开关（boolean，默认 false，A-28）。
%%
%% 镜像 override_payment_gateway_enabled/0：只有精确的 "true"/"1" 才开启，其余一律
%% 关闭。关闭时 adm_plugin_handler 的 7 个写端点返回 ?ERR_FEATURE_DISABLED（审计
%% #43/#44：install 的 Path 无白名单 + 签名 100% 放行，admin 可达即代码加载面）。
-spec override_plugin_lifecycle_enabled() -> ok.
override_plugin_lifecycle_enabled() ->
    case os:getenv("IMBOY_PLUGIN_LIFECYCLE_ENABLED") of
        Value when is_list(Value), length(Value) > 0 ->
            Enabled =
                case string:trim(string:lowercase(Value)) of
                    "true" -> true;
                    "1" -> true;
                    _ -> false
                end,
            application:set_env(imboy, plugin_lifecycle_enabled, Enabled),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖 install Path 的受控插件根（SEC-02，审计 #43）。
%% IMBOY_PLUGIN_ROOT -> {imboy, plugin_root}（binary 路径，相对按 cwd）。
%% 默认 priv/plugins（见 imboy_plugin_path）。
-spec override_plugin_root() -> ok.
override_plugin_root() ->
    case os:getenv("IMBOY_PLUGIN_ROOT") of
        Value when is_list(Value), length(Value) > 0 ->
            application:set_env(
                imboy, plugin_root, unicode:characters_to_binary(Value)
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖可信签名公钥文件列表（SEC-02，审计 #44；business 强制口径）。
%% IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES：逗号分隔的公钥文件路径（raw 32
%% 字节 Ed25519 公钥文件），空段跳过。与 deploy/preflight.sh 2c 段检查的
%% 环境变量同名对齐；文件不存在/内容非法由 imboy_plugin_signature 在
%% 加载时跳过（fail-closed：结果集合变小即更严，validate_config 拒绝）。
-spec override_plugin_trusted_key_files() -> ok.
override_plugin_trusted_key_files() ->
    case os:getenv("IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES") of
        Value when is_list(Value), length(Value) > 0 ->
            Files = [
                unicode:characters_to_binary(string:trim(F))
             || F <- string:split(Value, ",", all), string:trim(F) =/= ""
            ],
            application:set_env(imboy, plugin_trusted_public_key_files, Files),
            ok;
        _ ->
            ok
    end.

%% @doc 覆盖百度千帆 API 配置
-spec override_qianfan() -> ok.
override_qianfan() ->
    case application:get_env(imboy, qianfan) of
        {ok, QfConf} when is_map(QfConf) ->
            Qf1 = maybe_override_map(
                QfConf,
                api_key,
                "IMBOY_QIANFAN_API_KEY",
                fun(V) -> unicode:characters_to_binary(V) end
            ),
            Qf2 = maybe_override_map(
                Qf1,
                secret_key,
                "IMBOY_QIANFAN_SECRET_KEY",
                fun(V) -> unicode:characters_to_binary(V) end
            ),
            Qf3 = maybe_override_map(
                Qf2,
                auth_access_key,
                "IMBOY_QIANFAN_AUTH_ACCESS_KEY",
                fun(V) -> unicode:characters_to_binary(V) end
            ),
            Qf4 = maybe_override_map(
                Qf3,
                auth_secret_key,
                "IMBOY_QIANFAN_AUTH_SECRET_KEY",
                fun(V) -> unicode:characters_to_binary(V) end
            ),
            application:set_env(imboy, qianfan, Qf4),
            ok;
        _ ->
            ok
    end.

%% @doc 若环境变量存在则覆盖 map 中的 key
-spec maybe_override_map(map(), atom(), string(), fun((string()) -> term())) -> map().
maybe_override_map(Map, Key, EnvVar, Transform) ->
    case os:getenv(EnvVar) of
        false ->
            Map;
        Value when is_list(Value), length(Value) > 0 ->
            Map#{Key => Transform(Value)};
        _ ->
            Map
    end.

%% @doc 若环境变量存在则覆盖 proplist 中的 key（string 类型）
-spec maybe_override_proplist(list(), atom(), string()) -> list().
maybe_override_proplist(PropList, Key, EnvVar) ->
    case os:getenv(EnvVar) of
        false ->
            PropList;
        Value when is_list(Value), length(Value) > 0 ->
            lists:keystore(Key, 1, PropList, {Key, Value});
        _ ->
            PropList
    end.

%% @doc 若环境变量存在则覆盖 proplist 中的 key（integer 类型）
-spec maybe_override_proplist_int(list(), atom(), string()) -> list().
maybe_override_proplist_int(PropList, Key, EnvVar) ->
    case os:getenv(EnvVar) of
        false ->
            PropList;
        Value when is_list(Value), length(Value) > 0 ->
            lists:keystore(Key, 1, PropList, {Key, list_to_integer(Value)});
        _ ->
            PropList
    end.

-spec maybe_override_proplist_binary(list(), atom(), string()) -> list().
maybe_override_proplist_binary(PropList, Key, EnvVar) ->
    case os:getenv(EnvVar) of
        Value when is_list(Value), length(Value) > 0 ->
            lists:keystore(Key, 1, PropList, {Key, unicode:characters_to_binary(Value)});
        _ ->
            PropList
    end.

-spec maybe_override_proplist_bool(list(), atom(), string()) -> list().
maybe_override_proplist_bool(PropList, Key, EnvVar) ->
    case os:getenv(EnvVar) of
        Value when is_list(Value), length(Value) > 0 ->
            lists:keystore(Key, 1, PropList, {Key, parse_feature_boolean(EnvVar, Value)});
        _ ->
            PropList
    end.

%% @doc 优先用 EnvVar1，不存在则回退 EnvVar2，都不存在则不覆盖
-spec maybe_override_map_fallback(map(), atom(), string(), string(), fun((string()) -> term())) ->
    map().
maybe_override_map_fallback(Map, Key, EnvVar1, EnvVar2, Transform) ->
    case os:getenv(EnvVar1) of
        Val when is_list(Val), length(Val) > 0 ->
            Map#{Key => Transform(Val)};
        _ ->
            maybe_override_map(Map, Key, EnvVar2, Transform)
    end.

%% @doc 覆盖产品体验开关（chat | workspace，安装级，双体验 §4.1 / Decision Brief R4.4）。
%%
%% 与 override_product_profile/0 的 fail-closed（非法值 erlang:error 拒启）语义
%% product_profile 配置能力策略，非法值会拒绝启动。
%% product_experience 只决定客户端呈现 chat / workspace 哪种形态，错误值的后果
%% 是"形态不对"而非安全问题，缺失/非法值一律降级 chat 并记 warning，不拒启。
%% 读取/校验 API 见 product_experience.erl；/api/v1/init 下发
%% {effective_product_experience, config_version} 两字段。
-spec override_product_experience() -> ok.
override_product_experience() ->
    Experience =
        case os:getenv("IMBOY_PRODUCT_EXPERIENCE") of
            E when is_list(E), length(E) > 0 ->
                Bin = unicode:characters_to_binary(string:lowercase(string:trim(E))),
                case lists:member(Bin, [<<"chat">>, <<"workspace">>]) of
                    true ->
                        binary_to_atom(Bin, utf8);
                    false ->
                        ?LOG_WARNING(
                            "invalid IMBOY_PRODUCT_EXPERIENCE '~ts', fallback to chat", [Bin]
                        ),
                        chat
                end;
            _ ->
                chat
        end,
    application:set_env(imboy, product_experience, Experience),
    ok.
