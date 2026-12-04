-module(enterprise_sso_repo).

-moduledoc "BE10 SSO 身份交换仓储（断言 nonce 分键/ticket digest-only/aud 受众/密钥取数）。".
%%%
% 断言 nonce 物理独立表（enterprise_internal_assertion_nonce，migration
% 00000310）——与请求 nonce 表（enterprise_internal_request_nonce）互不
% 可见，跨用途重放结构上不可能（ADR-09 分键条款强兑现）。
% ON CONFLICT 语义=assertion_replay（区别于请求侧 invalid_credential——
% 调用方为持钥系统后端，该 oracle 可接受，PREP-12 §D）。
%%%

-export([
    find_key_by_credential_id/2,
    aud_registered_tx/3,
    reserve_assertion_nonce_tx/4,
    binding_ext_org_tx/3,
    insert_ticket_tx/13,
    lock_ticket_tx/2,
    consume_ticket_tx/2,
    list_auds_tx/2,
    add_aud_tx/3,
    remove_aud_tx/3
]).

%%%===================================================================
%%% 接入密钥取数（断言验签 Secret；零暴露——Secret 只进验签）
%%%===================================================================

%% @doc 按 credential_id 取 active 接入密钥（含 AEAD secret + 前缀 locator）。
-spec find_key_by_credential_id(any(), integer()) ->
    {ok, map()} | {error, not_found | term()}.
find_key_by_credential_id(Conn, CredId) when is_integer(CredId) ->
    Sql =
        <<
            "SELECT id, integration_system_id, credential_prefix, status, signing_secret_enc"
            " FROM enterprise_integration_access_key WHERE id=$1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [CredId]) of
        {ok, [Row | _]} -> {ok, decorate_secret(Row)};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

decorate_secret(Row) ->
    Res = signing_secret(maps:get(<<"signing_secret_enc">>, Row, undefined)),
    io:format(
        user,
        "~nBE10DBG decorate res=~p get_env=~p self=~p~n",
        [Res, application:get_env(imboy, postgre_aes_key), self()]
    ),
    case Res of
        {ok, Secret} -> Row#{<<"signing_secret">> => Secret};
        _ -> Row
    end.

signing_secret(undefined) ->
    {error, signing_key_unavailable};
signing_secret(Encrypted) when is_binary(Encrypted) ->
    case aes_key() of
        {ok, Key} ->
            case elib_cipher:aes_gcm_decrypt(Encrypted, Key) of
                {ok, Secret} -> {ok, Secret};
                {error, _} -> {error, signing_key_unavailable}
            end;
        Error ->
            Error
    end.

aes_key() ->
    case config_ds:env(postgre_aes_key, <<>>) of
        Key when is_binary(Key), Key =/= <<>> ->
            {ok, crypto:hash(sha256, Key)};
        Key when is_list(Key), Key =/= [] ->
            {ok, crypto:hash(sha256, Key)};
        _ ->
            {error, signing_key_unavailable}
    end.

%%%===================================================================
%%% aud 受众（缺省拒绝）
%%%===================================================================

%% @doc aud 是否在该系统注册集合（缺省拒绝；'*' 不特判=同为未注册即拒）。
-spec aud_registered_tx(any(), integer(), binary()) -> boolean() | {error, term()}.
aud_registered_tx(Conn, SystemId, Aud) when is_integer(SystemId), is_binary(Aud) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT 1 FROM enterprise_integration_sso_audience"
                " WHERE integration_system_id=$1 AND aud=$2 LIMIT 1"
            >>,
            [SystemId, Aud]
        )
    of
        {ok, [_ | _]} -> true;
        {ok, []} -> false;
        {error, Reason} -> {error, Reason}
    end;
aud_registered_tx(_, _, _) ->
    {error, badarg}.

%%%===================================================================
%%% 断言 nonce（独立表；ON CONFLICT=replay）
%%%===================================================================

%% @doc jti 预留。返回 ok=首次预留成功；{error, replay}=已预留（重放）。
-spec reserve_assertion_nonce_tx(any(), binary(), binary(), integer()) ->
    ok | {error, replay | term()}.
reserve_assertion_nonce_tx(Conn, KeyLocator, Jti, Exp) when
    is_binary(KeyLocator), is_binary(Jti), is_integer(Exp)
->
    Cleanup =
        <<
            "DELETE FROM enterprise_internal_assertion_nonce WHERE ctid IN "
            "(SELECT ctid FROM enterprise_internal_assertion_nonce "
            "WHERE expires_at<clock_timestamp() LIMIT 1000)"
        >>,
    case elib_pg:execute(Conn, Cleanup, []) of
        {ok, _} ->
            Sql =
                <<
                    "INSERT INTO enterprise_internal_assertion_nonce"
                    " (key_locator, nonce, expires_at)"
                    " SELECT $1,$2,to_timestamp($3::bigint+301)"
                    " ON CONFLICT (key_locator, nonce) DO NOTHING RETURNING nonce"
                >>,
            case elib_pg:query(Conn, Sql, [KeyLocator, Jti, Exp]) of
                {ok, [_ | _]} -> ok;
                {ok, []} -> {error, replay};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end;
reserve_assertion_nonce_tx(_, _, _, _) ->
    {error, badarg}.

%%%===================================================================
%%% 绑定登记 ext_org（SD-01 联动 ⑦）
%%%===================================================================

%% @doc 该 (system, org) 绑定登记的 external_organization_id 原始字节。
-spec binding_ext_org_tx(any(), integer(), integer()) ->
    {ok, binary()} | {error, not_found | term()}.
binding_ext_org_tx(Conn, SystemId, OrgId) when is_integer(SystemId), is_integer(OrgId) ->
    Sql =
        <<
            "SELECT external_organization_id FROM enterprise_integration_org_binding"
            " WHERE system_id=$1 AND organization_id=$2 AND enabled"
            " AND revoked_at IS NULL LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [SystemId, OrgId]) of
        {ok, [#{<<"external_organization_id">> := Ext} | _]} -> {ok, Ext};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
binding_ext_org_tx(_, _, _) ->
    {error, badarg}.

%%%===================================================================
%%% ticket（digest-only 存储）
%%%===================================================================

%% ---- aud 受众 adm 管理（GI-33 INT01-FROZEN；简版：无 CAS，add/remove
%% 幂等+审计由调用方 logic 层落；configuration_version bump 沿 GI-15 模式
%% 由调用方 logic 层经 system repo 执行）----

-spec list_auds_tx(any(), integer()) -> {ok, [binary()]} | {error, term()}.
list_auds_tx(Conn, SystemId) when is_integer(SystemId) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT aud FROM enterprise_integration_sso_audience"
            " WHERE integration_system_id=$1 ORDER BY aud"
        >>,
        [SystemId]
    );
list_auds_tx(_, _) ->
    {error, badarg}.

-spec add_aud_tx(any(), integer(), binary()) -> {ok, added | exists} | {error, term()}.
add_aud_tx(Conn, SystemId, Aud) when is_integer(SystemId), is_binary(Aud) ->
    case
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_integration_sso_audience"
                " (integration_system_id, aud) VALUES ($1,$2)"
                " ON CONFLICT (integration_system_id, aud) DO NOTHING RETURNING aud"
            >>,
            [SystemId, Aud]
        )
    of
        {ok, [_ | _]} -> {ok, added};
        {ok, []} -> {error, exists};
        {error, Reason} -> {error, Reason}
    end;
add_aud_tx(_, _, _) ->
    {error, badarg}.

-spec remove_aud_tx(any(), integer(), binary()) -> {ok, removed} | {error, not_found | term()}.
remove_aud_tx(Conn, SystemId, Aud) when is_integer(SystemId), is_binary(Aud) ->
    case
        elib_pg:execute(
            Conn,
            <<
                "DELETE FROM enterprise_integration_sso_audience"
                " WHERE integration_system_id=$1 AND aud=$2"
            >>,
            [SystemId, Aud]
        )
    of
        {ok, 1} -> {ok, removed};
        {ok, 0} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
remove_aud_tx(_, _, _) ->
    {error, badarg}.

%% @doc 票据落库（ticket/jti 均 digest 入库；明文只在传输/响应一次性出现）。
-spec insert_ticket_tx(
    any(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    integer()
) ->
    {ok, map()} | {error, term()}.
insert_ticket_tx(
    Conn,
    TicketDigest,
    OrgId,
    SystemId,
    KeyLocator,
    ExtOrg,
    ExtSub,
    Iat,
    Exp,
    JtiDigest,
    Aud,
    CodeChallenge,
    ExpiresAtMs
) ->
    Sql =
        <<
            "INSERT INTO enterprise_sso_login_ticket"
            " (ticket_digest, organization_id, integration_system_id, key_locator,"
            "  ext_org, ext_sub, iat, exp, jti_digest, aud, code_challenge, expires_at)"
            " VALUES ($1,$2,$3,$4,$5,$6,$7,$8,$9,$10,$11,"
            "  to_timestamp($12::bigint)) RETURNING ticket_digest"
        >>,
    case
        elib_pg:query(Conn, Sql, [
            TicketDigest,
            OrgId,
            SystemId,
            KeyLocator,
            ExtOrg,
            ExtSub,
            Iat,
            Exp,
            JtiDigest,
            Aud,
            CodeChallenge,
            ExpiresAtMs
        ])
    of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, insert_empty_result};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 行锁取票（未消费未过期）；resolves ext_user_id_int=绑定 Human uid。
-spec lock_ticket_tx(any(), binary()) -> {ok, map()} | {error, not_found | term()}.
lock_ticket_tx(Conn, TicketDigest) ->
    Sql =
        <<
            "SELECT t.ticket_digest, t.integration_system_id, t.key_locator,"
            " t.ext_org, t.ext_sub, t.iat, t.exp, t.jti_digest, t.aud,"
            " t.code_challenge, t.expires_at, eei.user_id AS ext_user_id_int"
            " FROM enterprise_sso_login_ticket t"
            " JOIN enterprise_external_identity eei ON"
            "  eei.integration_system_id=t.integration_system_id"
            "  AND eei.external_user_id=t.ext_sub AND eei.status='active'"
            " WHERE t.ticket_digest=$1 AND t.consumed_at IS NULL"
            " AND t.expires_at>clock_timestamp() LIMIT 1 FOR UPDATE OF t"
        >>,
    case elib_pg:query(Conn, Sql, [TicketDigest]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc CAS 单次消费（oa_sso_logic 冻结先例同款）。
-spec consume_ticket_tx(any(), binary()) -> {ok, binary()} | {error, not_found | term()}.
consume_ticket_tx(Conn, TicketDigest) ->
    Sql =
        <<
            "UPDATE enterprise_sso_login_ticket SET consumed_at=now()"
            " WHERE ticket_digest=$1 AND consumed_at IS NULL RETURNING ticket_digest"
        >>,
    case elib_pg:query(Conn, Sql, [TicketDigest]) of
        {ok, [Row | _]} -> {ok, maps:get(<<"ticket_digest">>, Row)};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.
