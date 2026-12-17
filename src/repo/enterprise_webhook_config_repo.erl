-module(enterprise_webhook_config_repo).

-moduledoc "BE11 integration_system 腿 Webhook 配置仓储（ADR-08 来源解耦）——\n"
"enterprise_webhook_config 表访问（迁移 00000311）。双读单写（PREP-25 F-3\n"
"冻结）：App 腿 bot 行载体零触碰，本模块只服务 system 腿。\n"
"signing_secret 为独立 AEAD 密文（输入零依赖 application_key / ibs_ 入站\n"
"密钥——ADR-08 R1 派生禁令；生成侧恒 logic new_secret() CSPRNG）。".

-export([
    next_id/0,
    find_live_tx/3,
    find_by_id_tx/2,
    insert_tx/2,
    update_endpoint_tx/6,
    rotate_secret_tx/3,
    set_status_tx/4,
    soft_delete_tx/3,
    list_by_system_tx/5,
    secret_enc_of_tx/3,
    secret_enc_of/2,
    decrypt_secret/1,
    encrypt_secret/1
]).

-include_lib("epgsql/include/epgsql.hrl").
-include("log.hrl").

%% AEAD 明文失败码（与 bot verify_token 同源密钥族，缺配置 fail-closed）
-define(ERR_KEY_MISSING, signing_key_unavailable).

%%%===================================================================
%%% ID
%%%===================================================================

-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_webhook_config).

tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_webhook_config">>).

%%%===================================================================
%%% 读
%%%===================================================================

%% @doc 活配置行（(org, system) 唯一锚；软删行不解析——F-6 重建语义）。
-spec find_live_tx(any(), integer(), integer()) -> {ok, map()} | {error, not_found}.
find_live_tx(Conn, OrgId, SystemId) when is_integer(OrgId), is_integer(SystemId) ->
    Tb = tablename(),
    Sql =
        <<
            "SELECT id, organization_id, integration_system_id, url, events::text AS events,"
            " status, endpoint_generation, configuration_version, last_rotated_at,"
            " signing_secret_enc, created_at, updated_at FROM ",
            Tb/binary,
            " WHERE organization_id = $1 AND integration_system_id = $2"
            " AND deleted_at IS NULL LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, SystemId]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG("ewc find_live error ~p~n", [Reason]),
            {error, Reason}
    end.

-spec find_by_id_tx(any(), integer()) -> {ok, map()} | {error, not_found}.
find_by_id_tx(Conn, Id) when is_integer(Id) ->
    Tb = tablename(),
    SysTb = elib_pg_sql:public_tablename(<<"enterprise_integration_system">>),
    Sql =
        <<
            "SELECT c.id, c.organization_id, c.integration_system_id, c.url,"
            " c.events::text AS events, c.status, c.endpoint_generation,"
            " c.configuration_version, c.last_rotated_at, c.deleted_at,"
            " c.created_at, c.updated_at, s.name AS system_name,"
            " s.display_name AS system_display_name, s.status AS system_status"
            " FROM ",
            Tb/binary,
            " c JOIN ",
            SysTb/binary,
            " s ON s.id = c.integration_system_id WHERE c.id = $1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG("ewc find_by_id error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc 系统侧配置分页（GI-17；含系统 display 快照；无 secret）。
-spec list_by_system_tx(any(), integer(), undefined | integer(), integer(), integer()) ->
    {ok, [map()]} | {error, term()}.
list_by_system_tx(Conn, SystemId, StatusFilter, Page0, Size0) ->
    Page = clamp_page(Page0),
    Size = clamp_size(Size0),
    Tb = tablename(),
    SysTb = elib_pg_sql:public_tablename(<<"enterprise_integration_system">>),
    {WhereExtra, Params0} =
        case StatusFilter of
            undefined -> {<<>>, [SystemId]};
            S -> {<<" AND c.status = $2">>, [SystemId, S]}
        end,
    Sql =
        <<
            "SELECT c.id, c.organization_id, c.integration_system_id, c.url,"
            " c.events::text AS events, c.status, c.endpoint_generation,"
            " c.configuration_version, c.last_rotated_at, c.deleted_at,"
            " c.created_at, c.updated_at, s.display_name AS system_display_name"
            " FROM ",
            Tb/binary,
            " c JOIN ",
            SysTb/binary,
            " s ON s.id = c.integration_system_id"
            " WHERE c.integration_system_id = $1",
            WhereExtra/binary,
            " ORDER BY c.created_at DESC, c.id DESC LIMIT $",
            (integer_to_binary(length(Params0) + 1))/binary,
            " OFFSET $",
            (integer_to_binary(length(Params0) + 2))/binary
        >>,
    case elib_pg:query(Conn, Sql, Params0 ++ [Size, (Page - 1) * Size]) of
        {ok, Rows} when is_list(Rows) -> {ok, Rows};
        {error, Reason} ->
            ?ERROR_LOG("ewc list error ~p~n", [Reason]),
            {error, Reason}
    end.

%%%===================================================================
%%% 写
%%%===================================================================

-spec insert_tx(any(), map()) -> {ok, map()} | {error, term()}.
insert_tx(Conn, Row) when is_map(Row) ->
    Id = maps:get(id, Row),
    OrgId = maps:get(organization_id, Row),
    SystemId = maps:get(integration_system_id, Row),
    Url = maps:get(url, Row),
    EventsJson = maps:get(events_json, Row),
    Status = maps:get(status, Row, 1),
    SecretEnc = maps:get(signing_secret_enc, Row),
    Tb = tablename(),
    Sql =
        <<
            "INSERT INTO ",
            Tb/binary,
            " (id, organization_id, integration_system_id, url, events, status,"
            " signing_secret_enc) VALUES ($1,$2,$3,$4,$5::jsonb,$6,$7)"
        >>,
    case
        elib_pg:execute_count(Conn, Sql, [
            Id, OrgId, SystemId, Url, EventsJson, Status, SecretEnc
        ])
    of
        {ok, 1} ->
            {ok, #{
                <<"id">> => Id,
                <<"organization_id">> => OrgId,
                <<"integration_system_id">> => SystemId,
                <<"url">> => Url,
                <<"events">> => EventsJson,
                <<"status">> => Status,
                <<"endpoint_generation">> => 0,
                <<"configuration_version">> => 1
            }};
        {ok, _} ->
            {error, insert_failed};
        {error, #error{code = <<"23505">>}} ->
            {error, config_conflict};
        {error, #error{code = <<"23503">>}} ->
            {error, system_not_found};
        {error, Reason} ->
            ?ERROR_LOG("ewc insert error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc 端点更新（INT-52 upsert 的更新腿）：url/events/status + 版本推进。
-spec update_endpoint_tx(any(), integer(), binary(), binary(), integer(), integer()) ->
    {ok, integer()} | {error, term()}.
update_endpoint_tx(Conn, Id, Url, EventsJson, Status, ExpectedVersion) ->
    Tb = tablename(),
    Sql =
        <<
            "UPDATE ",
            Tb/binary,
            " SET url = $2, events = $3::jsonb, status = $4,"
            " configuration_version = configuration_version + 1,"
            " endpoint_generation = endpoint_generation + 1, updated_at = now()"
            " WHERE id = $1 AND configuration_version = $5 AND deleted_at IS NULL"
        >>,
    case elib_pg:execute_count(Conn, Sql, [Id, Url, EventsJson, Status, ExpectedVersion]) of
        {ok, 1} ->
            {ok, bumped};
        {ok, 0} ->
            {error, version_conflict};
        {error, Reason} ->
            ?ERROR_LOG("ewc update_endpoint error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc 轮换签名密钥（GI-19/INT-52 rotate=true）：新 AEAD 密文 + 旧密钥
%% 原子失效（单行 UPDATE——E-2 立即失效语义，无双密钥并行窗）+ 代际推进
%% （worker 快照失配自然拒投旧端点）+ 版本推进。
-spec rotate_secret_tx(any(), integer(), binary()) -> {ok, bumped} | {error, term()}.
rotate_secret_tx(Conn, Id, SecretEnc) when is_binary(SecretEnc) ->
    Tb = tablename(),
    Sql =
        <<
            "UPDATE ",
            Tb/binary,
            " SET signing_secret_enc = $2, last_rotated_at = now(),"
            " endpoint_generation = endpoint_generation + 1,"
            " configuration_version = configuration_version + 1, updated_at = now()"
            " WHERE id = $1 AND deleted_at IS NULL"
        >>,
    case elib_pg:execute_count(Conn, Sql, [Id, SecretEnc]) of
        {ok, 1} ->
            {ok, bumped};
        {ok, 0} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG("ewc rotate error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc CAS 启停（GI-20）：expected_version 落空 → version_conflict。
-spec set_status_tx(any(), integer(), integer(), integer()) ->
    {ok, integer()} | {error, version_conflict | term()}.
set_status_tx(Conn, Id, Status, ExpectedVersion) ->
    Tb = tablename(),
    Sql =
        <<
            "UPDATE ",
            Tb/binary,
            " SET status = $2, configuration_version = configuration_version + 1,"
            " updated_at = now()"
            " WHERE id = $1 AND configuration_version = $3 AND deleted_at IS NULL"
            " RETURNING configuration_version"
        >>,
    case elib_pg:query(Conn, Sql, [Id, Status, ExpectedVersion]) of
        {ok, [#{<<"configuration_version">> := V} | _]} ->
            {ok, V};
        {ok, []} ->
            {error, version_conflict};
        {error, Reason} ->
            ?ERROR_LOG("ewc set_status error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc 软删（GI-21）：置 deleted_at + status=0；不物理删行（投递账本
%% 归属可解）；CAS。
-spec soft_delete_tx(any(), integer(), integer()) ->
    {ok, integer()} | {error, version_conflict | term()}.
soft_delete_tx(Conn, Id, ExpectedVersion) ->
    Tb = tablename(),
    Sql =
        <<
            "UPDATE ",
            Tb/binary,
            " SET deleted_at = now(), status = 0,"
            " configuration_version = configuration_version + 1, updated_at = now()"
            " WHERE id = $1 AND configuration_version = $2 AND deleted_at IS NULL"
            " RETURNING configuration_version"
        >>,
    case elib_pg:query(Conn, Sql, [Id, ExpectedVersion]) of
        {ok, [#{<<"configuration_version">> := V} | _]} ->
            {ok, V};
        {ok, []} ->
            {error, version_conflict};
        {error, Reason} ->
            ?ERROR_LOG("ewc soft_delete error ~p~n", [Reason]),
            {error, Reason}
    end.

%%%===================================================================
%%% Secret（独立 AEAD——输入零依赖任何入站密钥）
%%%===================================================================

%% @doc 池化取密文（worker 路径——无调用方事务，与 bot_repo:get_verify_token
%% 同款 elib_pg 池化 query；logic resolve_delivery_secret 'esys:' 分支专用）。
-spec secret_enc_of(integer(), integer()) -> {ok, binary()} | {error, not_found}.
secret_enc_of(OrgId, SystemId) when is_integer(OrgId), is_integer(SystemId) ->
    Tb = tablename(),
    Sql =
        <<
            "SELECT signing_secret_enc FROM ",
            Tb/binary,
            " WHERE organization_id = $1 AND integration_system_id = $2"
            " AND deleted_at IS NULL LIMIT 1"
        >>,
    case elib_pg:query(Sql, [OrgId, SystemId]) of
        {ok, [#{<<"signing_secret_enc">> := Enc} | _]} ->
            {ok, Enc};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG("ewc secret_enc error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc 密文取数（emit/worker/管理面签名路径；解密在 decrypt_secret/1）。
-spec secret_enc_of_tx(any(), integer(), integer()) ->
    {ok, binary()} | {error, not_found}.
secret_enc_of_tx(Conn, OrgId, SystemId) ->
    Tb = tablename(),
    Sql =
        <<
            "SELECT signing_secret_enc FROM ",
            Tb/binary,
            " WHERE organization_id = $1 AND integration_system_id = $2"
            " AND deleted_at IS NULL LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, SystemId]) of
        {ok, [#{<<"signing_secret_enc">> := Enc} | _]} ->
            {ok, Enc};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG("ewc secret_enc error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc AEAD 解密（同 sso_repo/bot_repo 密钥族 postgre_aes_key → sha256）。
-spec decrypt_secret(binary()) -> {ok, binary()} | {error, term()}.
decrypt_secret(Encrypted) when is_binary(Encrypted) ->
    case aes_key() of
        {ok, Key} ->
            case elib_cipher:aes_gcm_decrypt(Encrypted, Key) of
                {ok, Secret} -> {ok, Secret};
                {error, _} -> {error, ?ERR_KEY_MISSING}
            end;
        Error ->
            Error
    end.

%% @doc AEAD 加密（写入侧；明文恒 new_secret() CSPRNG 产物）。
-spec encrypt_secret(binary()) -> {ok, binary()} | {error, term()}.
encrypt_secret(Plain) when is_binary(Plain) ->
    case aes_key() of
        {ok, Key} -> elib_cipher:aes_gcm_encrypt(Plain, Key);
        Error -> Error
    end.

aes_key() ->
    case config_ds:env(postgre_aes_key, <<>>) of
        Key when is_binary(Key), Key =/= <<>> ->
            {ok, crypto:hash(sha256, Key)};
        Key when is_list(Key), Key =/= [] ->
            {ok, crypto:hash(sha256, Key)};
        _ ->
            {error, ?ERR_KEY_MISSING}
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

clamp_page(Page) when is_integer(Page), Page >= 1 -> min(Page, 1000);
clamp_page(_) -> 1.

clamp_size(Size) when is_integer(Size), Size >= 1 -> min(Size, 50);
clamp_size(_) -> 10.
