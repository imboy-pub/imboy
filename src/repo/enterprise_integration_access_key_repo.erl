-module(enterprise_integration_access_key_repo).

-moduledoc "第三方系统接入密钥（API Access Key）仓储层（BE01, ADR-01）。".

%% 逐字镜像 enterprise_application_credential_repo 的函数面与 AEAD 语义
%% （同一 master key 体系：postgre_aes_key / postgre_aes_key_old 双代回退）：
%% HMAC-SHA256 验签是对称运算，服务端必须能还原明文 secret 重算签名——
%% digest-only 存储密码学不可行（REVISED ADR-01 / R1 §1.1）。
%% 归属列是 integration_system_id（系统是平台级实体，无 organization_id）。

-export([
    tablename/0,
    next_id/0,
    signing_secret/1,
    create_tx/6,
    create_tx/7,
    find_by_prefix_tx/2,
    find_active_by_prefix_tx/2,
    find_by_id_tx/2,
    find_tx/2,
    lock_tx/2,
    list_by_system_tx/2,
    revoke_tx/2,
    touch_last_used_tx/2,
    expired_tx/2,
    current_locked_tx/2
]).

-include_lib("epgsql/include/epgsql.hrl").

%% 元数据面（redaction 红线：无 digest / 无 AEAD 列；治理面列表只用此组列）
-define(COLUMNS, <<
    "id, integration_system_id, credential_prefix, status, expires_at, "
    "last_used_at, revoked_at, created_by_adm_user_id, created_at"
>>).

%% 内部/认证全行面（含审计 digest 与 AEAD 列；绝不出现在任何 HTTP 投影中）
-define(FULL_COLUMNS, <<
    ?COLUMNS/binary, ", secret_sha256, signing_secret_enc"
>>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_integration_access_key">>).

-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_integration_access_key).

%% @doc 事务内创建密钥行（无签发人归因变体——测试/运维场景）。
-spec create_tx(any(), integer(), binary(), binary(), undefined | binary(), binary() | null) ->
    {ok, map()} | {error, prefix_conflict | invalid_secret | term()}.
create_tx(Conn, SystemId, CredentialPrefix, Secret, ExpiresAt, SecretSha256) ->
    create_tx(Conn, SystemId, CredentialPrefix, Secret, ExpiresAt, SecretSha256, null).

%% @doc 事务内创建密钥行。CredentialPrefix 是认证定位键（<<"ibs_", Id/binary>>），
%% Secret 明文只在此前的生成阶段出现一次；SecretSha256 是可选审计摘要
%% （验证不使用）；ActorAdmUserId 记录签发/轮换的管理员（可 null）。
%% 空 secret 前置拒绝，不产生任何 DB 写入。
%% credential_prefix 撞全局唯一归一 {error, prefix_conflict}。
-spec create_tx(
    any(), integer(), binary(), binary(), undefined | binary(), binary() | null, integer() | null
) ->
    {ok, map()} | {error, prefix_conflict | invalid_secret | term()}.
create_tx(Conn, SystemId, CredentialPrefix, Secret, ExpiresAt, SecretSha256, ActorAdmUserId) when
    is_integer(SystemId),
    is_binary(CredentialPrefix),
    CredentialPrefix =/= <<>>,
    is_binary(Secret),
    Secret =/= <<>>
->
    case encrypt_signing_secret(Secret) of
        {ok, Encrypted} ->
            create_tx1(
                Conn, SystemId, CredentialPrefix, Encrypted, ExpiresAt, SecretSha256, ActorAdmUserId
            );
        {error, _} = Error ->
            Error
    end;
create_tx(_Conn, _SystemId, _CredentialPrefix, _Secret, _ExpiresAt, _SecretSha256, _ActorAdmUserId) ->
    %% 空 secret 不做 AEAD（空串仍会加密成功，但强度归零；显式拒绝）
    {error, invalid_secret}.

create_tx1(Conn, SystemId, CredentialPrefix, Encrypted, ExpiresAt, SecretSha256, ActorAdmUserId) ->
    Tb = tablename(),
    Id = next_id(),
    Now = elib_dt:now(),
    ExpiresParam =
        case ExpiresAt of
            undefined -> null;
            Bin when is_binary(Bin) -> Bin
        end,
    Sql =
        <<"INSERT INTO ", Tb/binary,
            " (id, integration_system_id, credential_prefix, status, expires_at,"
            " created_at, secret_sha256, signing_secret_enc, created_by_adm_user_id)"
            " VALUES ($1, $2, $3, 'active', $4::timestamptz, $5, $6, $7, $8) RETURNING ",
            ?FULL_COLUMNS/binary>>,
    case
        elib_pg:query(Conn, Sql, [
            Id,
            SystemId,
            CredentialPrefix,
            ExpiresParam,
            Now,
            SecretSha256,
            Encrypted,
            ActorAdmUserId
        ])
    of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23505">>}} ->
            {error, prefix_conflict};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内按 prefix 全局定位密钥行（任意状态；active/expiry 判定在认证层）。
-spec find_by_prefix_tx(any(), binary()) -> {ok, map()} | {error, not_found | term()}.
find_by_prefix_tx(Conn, CredentialPrefix) when
    is_binary(CredentialPrefix), CredentialPrefix =/= <<>>
->
    Sql =
        <<"SELECT ", ?FULL_COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE credential_prefix = $1 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [CredentialPrefix]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内按 prefix 定位 active 且未过期的密钥行（含同行计算的 expired
%% 布尔，避免在 Erlang 侧解析时间格式；过期与否的最终判定仍在认证层完成）。
-spec find_active_by_prefix_tx(any(), binary()) -> {ok, map()} | {error, not_found | term()}.
find_active_by_prefix_tx(Conn, CredentialPrefix) when
    is_binary(CredentialPrefix), CredentialPrefix =/= <<>>
->
    Sql =
        <<"SELECT ", ?FULL_COLUMNS/binary,
            ", COALESCE(expires_at < CURRENT_TIMESTAMP, false) AS expired", " FROM ",
            (tablename())/binary, " WHERE credential_prefix = $1 AND status = 'active' LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [CredentialPrefix]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内按 id 定位密钥行（治理面轮换/撤销前置定位；含 AEAD 列供内部用）。
-spec find_by_id_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_by_id_tx(Conn, Id) when is_integer(Id) ->
    Sql =
        <<"SELECT ", ?FULL_COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE id = $1 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc find_by_id_tx 别名（镜像 App 域 repo 双名惯例）。
-spec find_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_tx(Conn, Id) ->
    find_by_id_tx(Conn, Id).

%% @doc 事务内锁定密钥行（调用方先锁 system 再锁 key，锁序见
%% enterprise_integration_system_repo:lock_tx/2 注释）。
-spec lock_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
lock_tx(Conn, Id) when is_integer(Id) ->
    Sql =
        <<"SELECT ", ?FULL_COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE id = $1 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内按 system 列出密钥**元数据**（无 signing_secret_enc；
%% redaction 红线：治理面列表绝不投影 AEAD 列/明文/digest）。
-spec list_by_system_tx(any(), integer()) -> {ok, [map()]} | {error, term()}.
list_by_system_tx(Conn, SystemId) when is_integer(SystemId) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE integration_system_id = $1 ORDER BY id">>,
    case elib_pg:query(Conn, Sql, [SystemId]) of
        {ok, Rows} when is_list(Rows) ->
            {ok, Rows};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内吊销密钥（幂等语义镜像 cred_repo：非 active → {error, not_active}；
%% 行不存在 → {error, not_found}）。
-spec revoke_tx(any(), integer()) -> ok | {error, not_found | not_active | term()}.
revoke_tx(Conn, Id) when is_integer(Id) ->
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status = 'revoked', revoked_at = $1::timestamptz"
            " WHERE id = $2 AND status = 'active' RETURNING id">>,
    case elib_pg:query(Conn, Sql, [Now, Id]) of
        {ok, [_Row | _]} ->
            ok;
        {ok, []} ->
            case find_tx(Conn, Id) of
                {ok, _} -> {error, not_active};
                {error, not_found} -> {error, not_found};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内记录最近认证时间（认证成功路径；不改变密钥生命周期）。
-spec touch_last_used_tx(any(), integer()) -> ok | {error, not_found | term()}.
touch_last_used_tx(Conn, Id) ->
    Now = elib_dt:now(),
    %% 使用时间只是尽力记录；权限锁/撤销持锁时跳过，不阻塞认证。
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET last_used_at = $1::timestamptz WHERE id IN (SELECT id FROM ",
            (tablename())/binary,
            " WHERE id = $2 AND status = 'active' FOR NO KEY UPDATE SKIP LOCKED)">>,
    case elib_pg:execute(Conn, Sql, [Now, Id]) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 必须在取得权限行锁后调用，避免等锁前的投影/事务开始时间判断过期。
-spec expired_tx(any(), integer()) -> {ok, boolean()} | {error, expiry_read_failed}.
expired_tx(Conn, Id) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT COALESCE(expires_at<=clock_timestamp(),"
                " false) AS expired FROM enterprise_integration_access_key WHERE id=$1"
            >>,
            [Id]
        )
    of
        {ok, [#{<<"expired">> := Expired}]} -> {ok, Expired};
        _ -> {error, expiry_read_failed}
    end.

%% R05 家族（IMBOY_Internal_API_ROOT）：事务内 FOR SHARE 行锁复核（镜像
%% App 臂 authority_for_share_tx 的「撤销先取锁时在途请求等待并按最新行
%% 判定」语义）：revoked/disabled → invalid_credential；过期 → credential_expired；
%% active 未过期 → ok；行缺失 fail-closed invalid_credential。
-spec current_locked_tx(any(), integer()) ->
    ok | {error, invalid_credential | credential_expired | internal_error}.
current_locked_tx(Conn, Id) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT status, COALESCE(expires_at <= clock_timestamp(), false) AS expired"
                " FROM enterprise_integration_access_key WHERE id = $1 FOR SHARE"
            >>,
            [Id]
        )
    of
        {ok, [#{<<"status">> := <<"active">>, <<"expired">> := false}]} -> ok;
        {ok, [#{<<"expired">> := true}]} -> {error, credential_expired};
        {ok, [_]} -> {error, invalid_credential};
        {ok, []} -> {error, invalid_credential};
        {error, _} -> {error, internal_error}
    end.

%% ===================================================================
%% AEAD（与 App 域同 master key 体系；镜像 cred_repo:290-322）
%% ===================================================================

%% Shared signing keys use the existing database AEAD master key. A digest-only
%% credential cannot sign: rotate it through the normal issuance path first.
-spec signing_secret(map()) -> {ok, binary()} | {error, signing_key_unavailable}.
signing_secret(#{<<"signing_secret_enc">> := Encrypted}) when is_binary(Encrypted) ->
    case signing_key(postgre_aes_key) of
        {ok, Key} ->
            case elib_cipher:aes_gcm_decrypt(Encrypted, Key) of
                {ok, _} = Ok -> Ok;
                {error, _} -> decrypt_previous(Encrypted)
            end;
        Error ->
            Error
    end;
signing_secret(_) ->
    {error, signing_key_unavailable}.

encrypt_signing_secret(Secret) ->
    case signing_key(postgre_aes_key) of
        {ok, Key} -> elib_cipher:aes_gcm_encrypt(Secret, Key);
        Error -> Error
    end.

decrypt_previous(Encrypted) ->
    case signing_key(postgre_aes_key_old) of
        {ok, Key} -> elib_cipher:aes_gcm_decrypt(Encrypted, Key);
        Error -> Error
    end.

signing_key(Name) ->
    case config_ds:env(Name, <<>>) of
        Key when is_binary(Key), Key =/= <<>> -> {ok, crypto:hash(sha256, Key)};
        Key when is_list(Key), Key =/= [] -> {ok, crypto:hash(sha256, Key)};
        _ -> {error, signing_key_unavailable}
    end.
