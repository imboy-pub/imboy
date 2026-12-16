-module(imboy_secret_policy).

%%%
%%% Task 12 / LT-06：三类核心 secret 的唯一校验源。
%%%
%%% jwt_key（终端 JWT）/ postgre_aes_key（PG 列加密）/ adm_cookie_secret
%%% （管理后台 cookie HMAC）三者在交付（strict）profile 下必须：
%%%   ① 存在（空串占位视同缺失）；
%%%   ② 达到最小长度（>= 32 字节， resisting brute force 的下界）；
%%%   ③ 两两互异（一类泄露不得波及另外两类——密钥拆分的本意）。
%%% imboy_boot_config:validate_runtime_config/0 的 strict 分支与
%%% deploy/preflight.sh 共同消费本模块的同一组规则常量，禁止各自实现。
%%%
%%% 开发（dev/local/test）profile：缺失时由 ensure_dev_defaults/0 派生
%%% node-local 稳定值（重启不变，节点间不同，且三值互异），保证开发可用
%%% 但不存在公开常量密钥。strict profile 下 ensure 不会被调用——
%%% validate_runtime_config 先行 fail-fast。
%%%
%%% 配套环境变量（imboy_env 覆盖层）：IMBOY_JWT_KEY / IMBOY_POSTGRE_AES_KEY /
%%% IMBOY_ADM_COOKIE_SECRET。
%%%
%%% 另含 imboy_app 迁出的 boot 期密钥/凭据供给（IMBOY-PG30 拆分，2026-12-16）：
%%% solidified_key/jwt_key/password_salt/postgre_aes_key 缺失派生、login RSA
%%% 密钥对（配置文件读取或 priv/dev_keys 持久化生成）、支付宝 PEM 文件回填、
%%% jverification 可选私钥解析、strict env 判定与必需凭据 fail-fast、
%%% darwin 工具链 PATH 补齐与企业密钥环 _FILE 装载。
%%%

-export([required_keys/0]).
-export([min_length/0]).
-export([validate_strict/0]).
-export([ensure_dev_defaults/0]).
%% boot 期密钥/凭据供给（imboy_app:start/2 启动链调用）
-export([ensure_tool_path/0]).
-export([ensure_solidified_keys/0]).
-export([ensure_jwt_key/0]).
-export([ensure_password_salt/0]).
-export([ensure_postgre_aes_key/0]).
-export([ensure_rsa_keys/0]).
-export([ensure_alipay_keys/0]).
-export([ensure_pg_password_not_default/0]).
-export([ensure_required_file/1]).
-export([ensure_required_secret/1]).
-export([runtime_env/0]).
-export([is_strict_env/1]).
-export([priv_dir/0]).

-include_lib("public_key/include/public_key.hrl").
-include("log.hrl").

-define(MIN_LENGTH, 32).

%% @doc 受本策略管辖的 secret 键（application env 键名）。
-spec required_keys() -> [jwt_key | postgre_aes_key | adm_cookie_secret].
required_keys() ->
    [jwt_key, postgre_aes_key, adm_cookie_secret].

%% @doc 最小长度（字节）。deploy/preflight.sh 的同名规则引用此值。
-spec min_length() -> 32.
min_length() ->
    ?MIN_LENGTH.

%% @doc strict（交付/生产）profile 校验：缺失/过短/相同都以 {error, Reason} 返回，
%% 由调用方 fail-fast（boot config 守卫: erlang:error；preflight: 报错退出）。
-spec validate_strict() -> ok | {error, term()}.
validate_strict() ->
    case missing_key(required_keys()) of
        {missing, Key} ->
            {error, {missing_required_config, Key}};
        false ->
            case short_key(required_keys()) of
                {short, Key, Len} ->
                    {error, {secret_too_short, Key, Len}};
                false ->
                    ensure_pairwise_distinct(required_keys())
            end
    end.

%% @doc 开发 profile 兜底：为缺失的键派生 node-local 稳定 dev 值。
%% 派生盐互异 ⇒ 三值互异；与既有 ensure_jwt_key/ensure_postgre_aes_key 的
%% node 哈希派生同模式（重启不变，开发会话/加密数据不因重启失效）。
%% strict profile 不会走到这里（validate_runtime_config 先行 fail-fast）。
-spec ensure_dev_defaults() -> ok.
ensure_dev_defaults() ->
    Seed = erlang:phash2(node()),
    ok = ensure_derived(jwt_key, <<"jwt:", (integer_to_binary(Seed))/binary>>, fun base64:encode/1),
    ok =
        ensure_derived(
            postgre_aes_key,
            <<"pgaes:", (integer_to_binary(Seed))/binary>>,
            fun(B) -> B end
        ),
    ok =
        ensure_derived(
            adm_cookie_secret,
            <<"admcookie:", (integer_to_binary(Seed))/binary>>,
            fun base64:encode/1
        ),
    ok.

%% ===================================================================
%% Boot 期密钥/凭据供给（imboy_app 拆出）
%% ===================================================================

-spec ensure_tool_path() -> ok.
ensure_tool_path() ->
    case os:type() of
        {unix, darwin} ->
            CurrentPath = os:getenv("PATH", ""),
            NewPath = "/opt/homebrew/bin:/usr/local/bin:" ++ CurrentPath,
            os:putenv("PATH", NewPath);
        _ ->
            ok
    end,
    ok.

%% @doc BE-W01 A02：企业密钥环 _FILE 装载守卫留在 imboy_app（铁律5 禁止
%% Core→Feature 反向依赖，其 -ifdef 引用 eb_keyring_file 不能进 src/lib）。

%% @doc 确保 solidified_key / solidified_key_iv 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast，此处无需处理。
%% 非生产环境：未配置则基于节点名哈希派生稳定 dev key（重启不变，节点间不同）。
-spec ensure_solidified_keys() -> ok.
ensure_solidified_keys() ->
    case normalize_secret(config_ds:env(solidified_key, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevKey = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
            DevIV = binary:part(DevKey, 0, 16),
            ok = application:set_env(imboy, solidified_key, DevKey),
            ok = application:set_env(imboy, solidified_key_iv, DevIV),
            logger:warning(
                "[imboy] solidified_key not set — generated node-local dev key. "
                "MUST set IMBOY_SOLIDIFIED_KEY in production."
            ),
            ok;
        _ ->
            %% key 已配置；若 iv 单独缺失也补全
            case normalize_secret(config_ds:env(solidified_key_iv, <<>>)) of
                <<>> ->
                    Seed = erlang:phash2(node()),
                    DevKey = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
                    DevIV = binary:part(DevKey, 0, 16),
                    ok = application:set_env(imboy, solidified_key_iv, DevIV),
                    logger:warning("[imboy] solidified_key_iv not set — using derived dev iv."),
                    ok;
                _ ->
                    ok
            end
    end.

%% @doc 确保 jwt_key 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast，此处无需处理。
%% 非生产环境：未配置则基于节点名哈希派生稳定 dev key（重启不变，节点间不同），
%% 与 ensure_solidified_keys 同模式。空串占位（sys.runtime.config）也视为未配置。
-spec ensure_jwt_key() -> ok.
ensure_jwt_key() ->
    case normalize_secret(config_ds:env(jwt_key, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevKey = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
            ok = application:set_env(imboy, jwt_key, DevKey),
            logger:warning(
                "[imboy] jwt_key not set — generated node-local dev key. "
                "MUST set IMBOY_JWT_KEY in production."
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 确保 password_salt 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast。非生产环境空串时派生稳定 dev salt
%% （MD5 回退路径用；新格式 HMAC-SHA512 每条记录独立盐不受影响）。
-spec ensure_password_salt() -> ok.
ensure_password_salt() ->
    case normalize_secret(config_ds:env(password_salt, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevSalt = base64:encode(crypto:hash(sha256, integer_to_binary(Seed))),
            ok = application:set_env(imboy, password_salt, DevSalt),
            logger:warning(
                "[imboy] password_salt not set — generated node-local dev salt. "
                "MUST set IMBOY_PASSWORD_SALT in production."
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 确保 postgre_aes_key 已就绪
%% 生产环境：validate_runtime_config 已 fail-fast。非生产环境空串时派生稳定
%% dev key（精确 32 字节，满足 elib_hasher:aes_key/0 的长度校验；PG encrypt/decrypt
%% 的 AES-256 要求 32 字节 key）。用 raw SHA256 bytes 而非 base64（后者 44 字节）。
%% 注意：已有 aes_cbc_ 前缀的加密 config 数据用旧 key 加密，换 key 后解密会返回
%% 默认值——非生产环境可接受（config_ds:get/2 有 Default 兜底）。
-spec ensure_postgre_aes_key() -> ok.
ensure_postgre_aes_key() ->
    case normalize_secret(config_ds:env(postgre_aes_key, <<>>)) of
        <<>> ->
            Seed = erlang:phash2(node()),
            DevKey = crypto:hash(sha256, integer_to_binary(Seed)),
            ok = application:set_env(imboy, postgre_aes_key, DevKey),
            logger:warning(
                "[imboy] postgre_aes_key not set — generated node-local dev key. "
                "MUST set IMBOY_POSTGRE_AES_KEY in production."
            ),
            ok;
        _ ->
            ok
    end.

%% @doc 确保生产环境数据库密码不是常见弱密码
-spec ensure_pg_password_not_default() -> ok.
ensure_pg_password_not_default() ->
    case application:get_env(imboy, pg_conf) of
        {ok, #{start_mfa := {_, _, [#{password := Pwd}]}}} ->
            BlockedPasswords = ["123456", "password", "abc54321", ""],
            case lists:member(Pwd, BlockedPasswords) of
                true ->
                    erlang:error(
                        {insecure_pg_password,
                            "Production database password is too weak or is a known default"}
                    );
                false ->
                    ok
            end;
        _ ->
            ok
    end.

%% @doc 确保 RSA 公私钥已就绪（PEM 二进制写入 application env）
%% 生产环境：配置文件路径，启动时读取；validate_runtime_config 已 fail-fast
%% 非生产环境：未配置则使用/生成 priv/dev_keys/login_rsa_{pub,priv}.pem
%%   - 首次启动自动生成并落盘；后续启动复用，保证客户端缓存的公钥有效
%%   - 仅 `make rel` 重建 release 时会丢失（release 目录整体重建）
%%   - 需要跨 release 稳定：显式配置 login_rsa_*_key_file 指向 release 外路径
-spec ensure_rsa_keys() -> ok.
ensure_rsa_keys() ->
    PubFile = normalize_secret(config_ds:env(login_rsa_pub_key_file, "")),
    PrivFile = normalize_secret(config_ds:env(login_rsa_priv_key_file, "")),
    case {PubFile, PrivFile} of
        {<<>>, _} ->
            %% 未配置文件路径 → 走 dev_keys 持久化默认路径
            {PubPem, PrivPem} = ensure_dev_rsa_keypair(),
            ok = application:set_env(imboy, login_rsa_pub_key, PubPem),
            ok = application:set_env(imboy, login_rsa_priv_key, PrivPem),
            %% jverification 共用 login 私钥（开发环境）
            ok = application:set_env(imboy, jverification_rsa_priv_key, PrivPem);
        {PubF, PrivF} ->
            {ok, PubPem} = file:read_file(binary_to_list(PubF)),
            {ok, PrivPem} = file:read_file(binary_to_list(PrivF)),
            ok = application:set_env(imboy, login_rsa_pub_key, PubPem),
            ok = application:set_env(imboy, login_rsa_priv_key, PrivPem),
            ok = application:set_env(
                imboy, jverification_rsa_priv_key, resolve_jverification_priv_key(PrivPem)
            )
    end,
    ok.

%% @doc 解析极光认证（一键登录）私钥 —— 可选能力，绝不阻断启动。
%% - 未配置（空）      → 复用 login 私钥
%% - 已配置且可读      → 使用独立私钥
%% - 已配置但不可读    → 告警 + 回退 login 私钥
%% N-5：旧实现对该键做裸 `{ok,P}=file:read_file`，当配置 login_rsa_*_key_file 后
%% 仍残留 jverification 默认路径（如 /etc/imboy/keys/login_rsa_priv.pem）时，
%% 文件缺失即 badmatch 拖垮**整个节点**；而该私钥仅被
%% imboy_sms:decrypt_jverification_phone/1 使用，运行期本就有 try/catch 降级，
%% 不应在 boot 期拿到生杀权。
-spec resolve_jverification_priv_key(binary()) -> binary().
resolve_jverification_priv_key(LoginPrivPem) ->
    case normalize_secret(config_ds:env(jverification_rsa_priv_key_file, "")) of
        <<>> ->
            LoginPrivPem;
        JvF ->
            case file:read_file(binary_to_list(JvF)) of
                {ok, Pem} ->
                    Pem;
                {error, Reason} ->
                    logger:warning(
                        "[imboy] jverification_rsa_priv_key_file=~ts unreadable (~p) — "
                        "falling back to login private key. Mount the file, set "
                        "IMBOY_JVERIFICATION_RSA_PRIV_KEY_FILE, or blank the key.",
                        [JvF, Reason]
                    ),
                    LoginPrivPem
            end
    end.

%% @doc 支付宝密钥支持文件路径形态（与 login_rsa_*_key_file 同思路）
%% alipay_private_key/alipay_public_key 的值以 <<"/">> 开头时视为 PEM 文件路径，
%% 启动时读取文件内容回填 application env；PEM 内联值（-----BEGIN 开头）不受影响。
%% 业务代码（payment_alipay_gateway / payment_sign / passport_logic）始终读 env 内容，
%% 无需感知配置形态。
-spec ensure_alipay_keys() -> ok.
ensure_alipay_keys() ->
    case payment_gateway:enabled() of
        false ->
            %% 社区版关闭外部支付网关时，默认模板中的支付证书路径不应成为
            %% 启动依赖；相关端点已在 handler 层拒绝。
            ok;
        true ->
            ok = resolve_secret_file(alipay_private_key),
            ok = resolve_secret_file(alipay_public_key)
    end.

-spec resolve_secret_file(atom()) -> ok.
resolve_secret_file(Key) ->
    case normalize_secret(config_ds:env(Key, <<>>)) of
        <<"/", _/binary>> = Path ->
            {ok, Pem} = file:read_file(binary_to_list(Path)),
            ok = application:set_env(imboy, Key, Pem);
        _ ->
            ok
    end.

%% @doc dev/local 环境 RSA 密钥对持久化逻辑
%% 优先读取 priv/dev_keys/login_rsa_{pub,priv}.pem
%% 若缺失则生成并落盘，保证重启后客户端缓存的公钥继续可用
-spec ensure_dev_rsa_keypair() -> {binary(), binary()}.
ensure_dev_rsa_keypair() ->
    PrivDir = priv_dir(),
    DevDir = filename:join(PrivDir, "dev_keys"),
    PubPath = filename:join(DevDir, "login_rsa_pub.pem"),
    PrivPath = filename:join(DevDir, "login_rsa_priv.pem"),
    case {file:read_file(PubPath), file:read_file(PrivPath)} of
        {{ok, PubPem}, {ok, PrivPem}} ->
            %% Reject old PKCS#1 (BEGIN RSA PUBLIC KEY) keys — Web Crypto API needs PKCS#8.
            case binary:match(PubPem, <<"-----BEGIN PUBLIC KEY-----">>) of
                nomatch ->
                    logger:warning(
                        "[imboy] dev_keys: old PKCS#1 public key detected, regenerating."
                    ),
                    regen_dev_rsa_keypair(DevDir, PubPath, PrivPath);
                _ ->
                    {PubPem, PrivPem}
            end;
        _ ->
            regen_dev_rsa_keypair(DevDir, PubPath, PrivPath)
    end.

-spec regen_dev_rsa_keypair(string(), string(), string()) -> {binary(), binary()}.
regen_dev_rsa_keypair(DevDir, PubPath, PrivPath) ->
    ok = filelib:ensure_dir(filename:join(DevDir, ".keep")),
    {PubPem, PrivPem} = generate_rsa_keypair(),
    ok = file:write_file(PubPath, PubPem),
    ok = file:write_file(PrivPath, PrivPem),
    logger:warning(
        "[imboy] login_rsa_*_key_file not configured — "
        "generated stable dev RSA-2048 keypair (SubjectPublicKeyInfo) at ~ts. "
        "Set IMBOY_LOGIN_RSA_PUB_KEY_FILE / IMBOY_LOGIN_RSA_PRIV_KEY_FILE "
        "in production (fail-fast rejects blank values).",
        [DevDir]
    ),
    {PubPem, PrivPem}.

%% @doc 生成 RSA-2048 密钥对，返回 {PubPem, PrivPem}
-spec generate_rsa_keypair() -> {binary(), binary()}.
generate_rsa_keypair() ->
    PrivKey = public_key:generate_key({rsa, 2048, 65537}),
    #'RSAPrivateKey'{modulus = Mod, publicExponent = Exp} = PrivKey,
    PubKey = #'RSAPublicKey'{modulus = Mod, publicExponent = Exp},
    PrivPem = public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', PrivKey)]),
    %% Use SubjectPublicKeyInfo (BEGIN PUBLIC KEY) for Web Crypto API 'spki' format compatibility.
    %% PKCS#1 (BEGIN RSA PUBLIC KEY) is NOT accepted by subtle.importKey('spki', ...).
    PubPem = public_key:pem_encode([public_key:pem_entry_encode('SubjectPublicKeyInfo', PubKey)]),
    {PubPem, PrivPem}.

%% @doc 生产环境：确保指定的文件路径配置项非空
-spec ensure_required_file(atom()) -> ok.
ensure_required_file(Key) ->
    case normalize_secret(config_ds:env(Key, "")) of
        <<>> ->
            erlang:error({missing_required_config, Key});
        _ ->
            ok
    end.

-spec ensure_required_secret(atom()) -> ok.
ensure_required_secret(Key) ->
    case normalize_secret(config_ds:env(Key, <<>>)) of
        <<>> ->
            erlang:error({missing_required_config, Key});
        _ ->
            ok
    end.

-spec runtime_env() -> binary().
runtime_env() ->
    %% 薄封装到 imboy_env:current/0，保留旧名以避免外部调用方破坏
    imboy_env:current().

-spec is_strict_env(binary()) -> boolean().
%% 默认严格：仅显式的 dev/local/test 宽松；空或未知 env 一律按生产严格对待，
%% 与 current/0 的文档约定一致，避免漏设环境标识时静默跳过 fail-fast 校验。
is_strict_env(Env) ->
    not lists:member(Env, [<<"dev">>, <<"local">>, <<"test">>]).

%% @doc code:priv_dir/1 返回 string() | {error, bad_name}；
%% 本应用运行期必然已加载，bad_name 视为致命配置错误而非可恢复分支。
-spec priv_dir() -> string().
priv_dir() ->
    case code:priv_dir(imboy) of
        Dir when is_list(Dir) -> Dir;
        {error, bad_name} -> erlang:error({badarg, imboy_priv_dir_unavailable})
    end.

-spec normalize_secret(term()) -> binary().
normalize_secret(undefined) ->
    <<>>;
normalize_secret(false) ->
    <<>>;
normalize_secret(Value) when is_binary(Value) ->
    Value;
normalize_secret(Value) when is_list(Value) ->
    %% sys.config 中的密钥按 UTF-8 字符串配置；非法 chardata 走 latin1 字节兜底
    %% （与 ec_cnv:to_binary 同语义，坏配置在 iolist_to_binary 处 fail-fast）
    case unicode:characters_to_binary(Value) of
        Bin when is_binary(Bin) -> Bin;
        {error, _, _} -> erlang:iolist_to_binary(Value);
        {incomplete, _, _} -> erlang:iolist_to_binary(Value)
    end;
normalize_secret(Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
normalize_secret(Value) ->
    ec_cnv:to_binary(Value).

%% ===================================================================
%% Internal
%% ===================================================================

-spec missing_key([atom()]) -> {missing, atom()} | false.
missing_key([Key | Rest]) ->
    case normalize_secret(config_ds:env(Key, <<>>)) of
        <<>> -> {missing, Key};
        _ -> missing_key(Rest)
    end;
missing_key([]) ->
    false.

-spec short_key([atom()]) -> {short, atom(), non_neg_integer()} | false.
short_key([Key | Rest]) ->
    Value = normalize_secret(config_ds:env(Key, <<>>)),
    Len = byte_size(Value),
    case Len < ?MIN_LENGTH of
        true -> {short, Key, Len};
        false -> short_key(Rest)
    end;
short_key([]) ->
    false.

%% @doc 两两互异校验；返回第一对相同键，全部互异则 ok。
-spec ensure_pairwise_distinct([atom()]) -> ok | {error, term()}.
ensure_pairwise_distinct(Keys) ->
    Values = [{Key, normalize_secret(config_ds:env(Key, <<>>))} || Key <- Keys],
    case first_duplicate(Values) of
        {K1, K2} -> {error, {secrets_must_differ, K1, K2}};
        false -> ok
    end.

-spec first_duplicate([{atom(), binary()}]) -> {atom(), atom()} | false.
first_duplicate([{K1, V} | Rest]) ->
    case [K2 || {K2, V2} <- Rest, V2 =:= V] of
        [K2 | _] ->
            {K1, K2};
        [] ->
            first_duplicate(Rest)
    end;
first_duplicate([]) ->
    false.

-spec ensure_derived(atom(), binary(), fun((binary()) -> binary())) -> ok.
ensure_derived(Key, Seed, Wrap) ->
    case normalize_secret(config_ds:env(Key, <<>>)) of
        <<>> ->
            DevKey = Wrap(crypto:hash(sha256, Seed)),
            ok = application:set_env(imboy, Key, DevKey),
            ok =
                ?WARN_LOG(
                    {dev_secret_derived, Key,
                        <<"set a real value via the matching IMBOY_* env in production">>}
                ),
            ok;
        _ ->
            ok
    end.
