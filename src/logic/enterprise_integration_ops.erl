-module(enterprise_integration_ops).

%%%
% 第三方系统接入密钥生命周期 ops 层（BE01, RUN IMBOY_APP_DECOUPLING_20261203_RUN01，
% ADR-01 / PRD §3.2/§5.1/§6.1）。
%
% 镜像 enterprise_internal_ops 的 App Credential 管线（create/issue/rotate/
% revoke/CAS 状态），差异：
%   * 归属是平台级 enterprise_integration_system（无 organization_id 维）；
%   * 凭证前缀是 `ibs_` 域（历史 Application 域已退役——确定性单域路由，
%     禁止 A-then-B fallthrough，ADR-01）；
%   * 轮换/撤销不触发企业绑定与员工身份映射重建（绑定挂 system 不挂 key，
%     PRD §3.2——表结构直接保证：绑定表 FK 引 integration_system_id，
%     本模块只动 access_key 行）。
%
% 一次性合同（secret-once）：明文 secret 只在签发/轮换的返回值出现一次
% （返回键 `secret_once`）；库内只有 AEAD 密文（signing_secret_enc）与可选
% 审计摘要 secret_sha256。依赖方向：handler(adm) → admin logic → 本模块 → repo。
%%%

-export([
    create_system_tx/4,
    create_system/3,
    set_system_status_cas_tx/4,
    set_system_status_cas/3,
    issue_key_tx/4,
    issue_key_tx/5,
    issue_key/3,
    rotate_key_tx/5,
    rotate_key/3,
    revoke_key_tx/3,
    revoke_key/2,
    system_status_tx/2,
    system_status/1,
    list_keys_tx/2,
    list_keys/1,
    generate_secret/0,
    secret_sha256/1,
    credential_prefix/1,
    credential_string/2,
    set_display_name_cas_tx/4,
    set_display_name_cas/3,
    ensure_shadow_account_tx/2
]).

-include("log.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%%%===================================================================
%%% System 治理
%%%===================================================================

%% @doc 事务内创建系统（status 默认 draft；审计由 admin logic 层追加）。
-spec create_system_tx(any(), binary(), binary(), integer() | null) ->
    {ok, map()} | {error, name_conflict | invalid_request | term()}.
%% BE08（OPEN-1 案 a）：注册事务内铸造影子服务账号——不可登录非 Human
%% service account（account_type=3 专用值；0=Human/1=AI Agent/2=system_bot
%% 已占用，migration 00000027/00000035 值域实测；user 表无 CHECK，值域为
%% 应用层约定）。from_id 承载：system 消息 from_id=影子 uid，零消息表 schema
%% 改动；展示层凭 origin sender_kind=system 渲染系统徽标（FL04）。
%% 平台四约束（R1-b-C，冻结前置）：①专用账号属性=account_type=3，登录链
%% （passport 密码/验证码；web 链 account_type=0 先例）一律拒绝建立会话；
%% ②不可作为目标（好友申请链同 user_not_found 形态拒绝）；③不可发现
%% （用户搜索排除）；④E2EE 结构性排除（无会话即无 device 行/密钥材料）。
%% account 约定 esys_<system_id>（uk_account 唯一索引承载幂等），昵称不带
%% 可读语义（发现链另有排除；此列仅为空值兜底）。
ensure_shadow_account_tx(Conn, SystemId) when is_integer(SystemId), SystemId > 0 ->
    Account = shadow_account(SystemId),
    case shadow_lookup(Conn, Account) of
        {ok, Uid} ->
            {ok, Uid};
        {error, not_found} ->
            Uid = elib_tsid:generate(user),
            %% password 存不可校验随机串（永不匹配任何口令，属性断言兜底）。
            LockedPassword = binary:encode_hex(crypto:strong_rand_bytes(32)),
            Sql =
                <<
                    "INSERT INTO public.\"user\" (id, account, password, nickname,"
                    " status, account_type, reg_ip, reg_cosv)"
                    " VALUES ($1, $2, $3, '', 1, 3, 'shadow', 'integration_system')"
                    " ON CONFLICT (account) DO NOTHING"
                >>,
            case elib_pg:execute(Conn, Sql, [Uid, Account, LockedPassword]) of
                {ok, _} ->
                    shadow_lookup(Conn, Account);
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            %% exists_non_shadow=命名冲突且非影子形态：fail-closed 不借行。
            {error, Reason}
    end;
ensure_shadow_account_tx(_Conn, _SystemId) ->
    {error, invalid_request}.

%% 影子账号查找走**调用方事务连接**（elib_pg:query(Conn,...)）——不用
%% user_repo:find_by_account（其内部 lookup 走 elib_pg:one 连接池 seam，
%% system 发送事务与无池测试环境均不可用；DB 异常被 value_or_empty 吞成
%% 空行会误判「冲突」）。
-spec shadow_lookup(any(), binary()) ->
    {ok, integer()} | {error, not_found | exists_non_shadow | term()}.
shadow_lookup(Conn, Account) ->
    Sql =
        <<"SELECT id, account_type FROM public.\"user\" WHERE account = $1 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [Account]) of
        {ok, [#{<<"id">> := Uid, <<"account_type">> := 3}]} when is_integer(Uid) ->
            {ok, Uid};
        {ok, [_Other]} ->
            {error, exists_non_shadow};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            {error, Reason}
    end.

-spec shadow_account(integer()) -> binary().
shadow_account(SystemId) ->
    <<"esys_", (integer_to_binary(SystemId))/binary>>.

create_system_tx(Conn, Name, DisplayName, ActorAdmUserId) ->
    %% BE08：注册链铸造点增补（BE02 owned_paths）——system 行与影子账号同
    %% 事务原子；ensure 幂等（uk_account ON CONFLICT DO NOTHING + 复核）。
    case enterprise_integration_system_repo:create_tx(Conn, Name, DisplayName, ActorAdmUserId) of
        {ok, Row} ->
            SystemId = maps:get(<<"id">>, Row),
            case ensure_shadow_account_tx(Conn, SystemId) of
                {ok, _ShadowUid} -> {ok, Row};
                {error, Reason} -> {error, Reason}
            end;
        {error, _} = Err ->
            Err
    end.

%% @doc 池化创建系统。
-spec create_system(binary(), binary(), integer() | null) -> {ok, map()} | {error, term()}.
create_system(Name, DisplayName, ActorAdmUserId) ->
    pool(fun(Conn) -> create_system_tx(Conn, Name, DisplayName, ActorAdmUserId) end).

%% @doc 事务内启停系统（CAS：draft/active/disabled/archived 四态与 App 域
%% APPLICATION_STATUSES 同序；archived 是终态——合法迁移由上层裁决）。
-spec set_system_status_cas_tx(any(), integer(), pos_integer(), binary()) ->
    ok | {error, invalid_status | not_found | version_conflict | term()}.
set_system_status_cas_tx(Conn, SystemId, ExpectedVersion, Status) ->
    case validate_lifecycle(Status) of
        ok when is_integer(SystemId), is_integer(ExpectedVersion) ->
            update_system_status(Conn, SystemId, ExpectedVersion, Status);
        ok ->
            {error, invalid_request};
        {error, _} = Err ->
            Err
    end.

update_system_status(Conn, SystemId, ExpectedVersion, Status) ->
    case enterprise_integration_system_repo:lock_tx(Conn, SystemId) of
        {ok, #{<<"configuration_version">> := ExpectedVersion}} ->
            case enterprise_source_revision:prepare_tx(Conn, integration_system, SystemId) of
                ok ->
                    enterprise_integration_system_repo:update_status_cas_tx(
                        Conn, SystemId, ExpectedVersion, Status
                    );
                {error, _} = Error ->
                    Error
            end;
        {ok, _System} ->
            {error, version_conflict};
        {error, _} = Error ->
            Error
    end.

%% BE08 GI-15：事务内 display_name CAS 修改（返回新 configuration_version）。
-spec set_display_name_cas_tx(any(), integer(), pos_integer(), binary()) ->
    {ok, pos_integer()} | {error, not_found | version_conflict | invalid_request | term()}.
set_display_name_cas_tx(Conn, SystemId, ExpectedVersion, DisplayName)
    when is_integer(SystemId), is_integer(ExpectedVersion), is_binary(DisplayName),
         byte_size(DisplayName) >= 1, byte_size(DisplayName) =< 256 ->
    %% Same system lock as target configuration mutation, before advisory target locks.
    case enterprise_integration_system_repo:lock_tx(Conn, SystemId) of
        {ok, #{<<"configuration_version">> := ExpectedVersion}} when SystemId > 0 ->
            case enterprise_announcement_group_revision:prepare_display_tx(Conn, SystemId) of
                ok -> enterprise_integration_system_repo:update_display_name_cas_tx(
                    Conn, SystemId, ExpectedVersion, DisplayName);
                {error, Reason} -> elib_pg:abort({rollback, Reason})
            end;
        {ok, _} -> {error, version_conflict};
        {error, _} = Error -> Error
    end;
set_display_name_cas_tx(_,_,_,_) -> {error, invalid_request}.

%% @doc 池化 display_name CAS 修改。
-spec set_display_name_cas(integer(), pos_integer(), binary()) ->
    {ok, pos_integer()} | {error, not_found | version_conflict | invalid_request | term()}.
set_display_name_cas(SystemId, ExpectedVersion, DisplayName) ->
    pool(fun(Conn) ->
        set_display_name_cas_tx(Conn, SystemId, ExpectedVersion, DisplayName)
    end).

%% @doc 池化 CAS 启停系统。
-spec set_system_status_cas(integer(), pos_integer(), binary()) ->
    ok | {error, invalid_status | not_found | version_conflict | term()}.
set_system_status_cas(SystemId, ExpectedVersion, Status) ->
    pool(fun(Conn) ->
        set_system_status_cas_tx(Conn, SystemId, ExpectedVersion, Status)
    end).

%%%===================================================================
%%% Access Key 生命周期
%%%===================================================================

%% @doc 事务内签发密钥（secret 由本模块生成；明文只在返回值出现一次）。
-spec issue_key_tx(any(), integer(), undefined | binary(), integer() | null) ->
    {ok, #{
        key_id := integer(),
        credential := binary(),
        prefix := binary(),
        secret_once := binary(),
        expires_at := undefined | binary()
    }}
    | {error, term()}.
issue_key_tx(Conn, SystemId, ExpiresAt, ActorAdmUserId) ->
    Secret = generate_secret(),
    issue_key_tx(Conn, SystemId, Secret, ExpiresAt, ActorAdmUserId).

%% @doc 事务内签发密钥（显式 secret——备份恢复等运维场景）。
%% 返回 #{key_id, prefix, credential(明文 ibs_<id>.<secret>), secret_once, expires_at}；
%% secret_once 与 credential 的 secret 部分相同（一次性合同的规范读取键）。
-spec issue_key_tx(any(), integer(), binary(), undefined | binary(), integer() | null) ->
    {ok, #{
        key_id := integer(),
        credential := binary(),
        prefix := binary(),
        secret_once := binary(),
        expires_at := undefined | binary()
    }}
    | {error, term()}.
issue_key_tx(Conn, SystemId, Secret, ExpiresAt, ActorAdmUserId) when
    is_binary(Secret), Secret =/= <<>>, is_integer(SystemId)
->
    PreId = enterprise_integration_access_key_repo:next_id(),
    Prefix = credential_prefix(PreId),
    case
        enterprise_integration_access_key_repo:create_tx(
            Conn, SystemId, Prefix, Secret, ExpiresAt, secret_sha256(Secret), ActorAdmUserId
        )
    of
        {ok, Row} ->
            %% 行 id 由 repo 生成（与 prefix 中的定位 id 独立）；
            %% key_id 以行 id 为准（撤销/轮换按行 id 定位——App 域同款注释）。
            KeyId = maps:get(<<"id">>, Row),
            {ok, #{
                key_id => KeyId,
                prefix => Prefix,
                credential => credential_string(Prefix, Secret),
                secret_once => Secret,
                expires_at => ExpiresAt
            }};
        {error, Reason} ->
            {error, Reason}
    end;
issue_key_tx(_Conn, _SystemId, _Secret, _ExpiresAt, _ActorAdmUserId) ->
    {error, invalid_secret}.

%% @doc 池化签发密钥（生成式）。
-spec issue_key(integer(), undefined | binary(), integer() | null) -> {ok, map()} | {error, term()}.
issue_key(SystemId, ExpiresAt, ActorAdmUserId) ->
    pool(fun(Conn) -> issue_key_tx(Conn, SystemId, ExpiresAt, ActorAdmUserId) end).

%% @doc 事务内轮换密钥（同事务：签发新密钥 + 撤销旧密钥；
%% 新密钥创建失败时旧密钥保持有效——轮换原子向安全侧倾斜，App 域同语义）。
%% 绑定与身份映射零触碰（绑定挂 system 不挂 key，PRD §3.2）。
-spec rotate_key_tx(any(), integer(), integer(), undefined | binary(), integer() | null) ->
    {ok, #{
        key_id := integer(),
        credential := binary(),
        prefix := binary(),
        secret_once := binary(),
        expires_at := undefined | binary(),
        rotated_from_prefix := binary()
    }}
    | {error, term()}.
rotate_key_tx(Conn, SystemId, OldKeyId, ExpiresAt, ActorAdmUserId) ->
    case rotation_system(Conn, SystemId, OldKeyId) of
        {ok, OldPrefix} ->
            case issue_key_tx(Conn, SystemId, ExpiresAt, ActorAdmUserId) of
                {ok, Issued} ->
                    case revoke_locked_key(Conn, OldKeyId) of
                        ok ->
                            {ok, Issued#{rotated_from_prefix => OldPrefix}};
                        {error, Reason} ->
                            throw({rollback, Reason})
                    end;
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 池化轮换密钥（新密钥默认永不过期）。
-spec rotate_key(integer(), integer(), integer() | null) -> {ok, map()} | {error, term()}.
rotate_key(SystemId, OldKeyId, ActorAdmUserId) ->
    pool(fun(Conn) -> rotate_key_tx(Conn, SystemId, OldKeyId, undefined, ActorAdmUserId) end).

%% @doc 事务内撤销密钥（幂等语义见 repo：非 active → {error, not_active}；
%% 行不存在或归属不符 → {error, not_found}）。
-spec revoke_key_tx(any(), integer(), integer()) ->
    ok | {error, not_found | not_active | term()}.
revoke_key_tx(Conn, SystemId, KeyId) when is_integer(SystemId), is_integer(KeyId) ->
    case rotation_system(Conn, SystemId, KeyId) of
        {ok, _OldPrefix} ->
            revoke_locked_key(Conn, KeyId);
        {error, _} = Err ->
            Err
    end;
revoke_key_tx(_Conn, _SystemId, _KeyId) ->
    {error, invalid_request}.

revoke_locked_key(Conn, KeyId) ->
    case enterprise_credential_revision:prepare_revoke_tx(Conn, integration_system, KeyId) of
        ok -> enterprise_integration_access_key_repo:revoke_tx(Conn, KeyId);
        {error, _} = Error -> Error
    end.

%% @doc 池化撤销密钥。
-spec revoke_key(integer(), integer()) -> ok | {error, term()}.
revoke_key(SystemId, KeyId) ->
    pool(fun(Conn) -> revoke_key_tx(Conn, SystemId, KeyId) end).

%%%===================================================================
%%% 状态查询（redacted：不含 AEAD 列 / 明文 / digest）
%%%===================================================================

%% @doc 事务内查询系统状态与密钥列表（仅元数据；redaction 红线）。
-spec system_status_tx(any(), integer()) -> {ok, map()} | {error, term()}.
%% BUG-005（API 验收 2026-12-19）：keys 原样嵌入了 list_keys_tx 的 {ok, [...]}
%% 元组——jsone 对未知 term 退化为 ~p 文本串，自检面
%% GET /api/internal/v1/application 返回 "keys":"{ok,[#{...}]}"。
%% 修复：解包为纯列表；任一查询失败统一 fail-closed 返回 error。
system_status_tx(Conn, SystemId) ->
    case
        {enterprise_integration_system_repo:find_tx(Conn, SystemId), list_keys_tx(Conn, SystemId)}
    of
        {{ok, System}, {ok, Keys}} ->
            {ok, #{
                system => system_view(System),
                keys => Keys
            }};
        {{error, Reason}, _} ->
            {error, Reason};
        {_, {error, Reason}} ->
            {error, Reason}
    end.

%% @doc 池化查询系统状态。
-spec system_status(integer()) -> {ok, map()} | {error, term()}.
system_status(SystemId) ->
    pool(fun(Conn) -> system_status_tx(Conn, SystemId) end).

%% @doc 事务内列出密钥元数据（无 signing_secret_enc / secret_sha256 / 明文）。
-spec list_keys_tx(any(), integer()) -> {ok, [map()]} | {error, term()}.
list_keys_tx(Conn, SystemId) ->
    enterprise_integration_access_key_repo:list_by_system_tx(Conn, SystemId).

%% @doc 池化列出密钥元数据。
-spec list_keys(integer()) -> {ok, [map()]} | {error, term()}.
list_keys(SystemId) ->
    pool(fun(Conn) -> list_keys_tx(Conn, SystemId) end).

%%%===================================================================
%%% 生成与派生（前缀/一次性合同的全链锚点）
%%%===================================================================

%% 32 字节 CSPRNG → base64url（无 padding，43 字符，熵 ≥ 256 bit）。
%% 与 enterprise_internal_ops:generate_secret/0 同款剥全 padding 惯例
%% （只剥 '=' padding，不丢数据字符）。
-spec generate_secret() -> binary().
generate_secret() ->
    Raw = crypto:strong_rand_bytes(32),
    B64 = base64:encode(Raw),
    <<<<(urlsafe(C))/binary>> || <<C>> <= B64, C =/= $=>>.

urlsafe($+) -> <<"-">>;
urlsafe($/) -> <<"_">>;
urlsafe(C) -> <<C>>.

%% @doc secret 的 SHA-256 小写 hex（64 字符；审计摘要，验证不使用）。
-spec secret_sha256(binary()) -> binary().
secret_sha256(Secret) when is_binary(Secret), Secret =/= <<>> ->
    binary:encode_hex(crypto:hash(sha256, Secret), lowercase).

%% @doc 系统域凭证前缀：`ibs_` ++ 定位 id（ADR-01 冻结前缀；
%% DB CHECK ^ibs_[0-9]+$ 与认证分派同形）。
-spec credential_prefix(pos_integer()) -> binary().
credential_prefix(Id) when is_integer(Id) ->
    <<"ibs_", (integer_to_binary(Id))/binary>>.

%% @doc 明文凭证串 `ibs_<id>.<secret>`（只在签发/轮换响应出现一次）。
-spec credential_string(binary(), binary()) -> binary().
credential_string(Prefix, Secret) when is_binary(Prefix), is_binary(Secret) ->
    <<Prefix/binary, ".", Secret/binary>>.

%%%===================================================================
%%% Internal
%%%===================================================================

-spec pool(fun()) -> term().
pool(Fun) ->
    case elib_pg:with_tx(Fun) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

%% 生命周期四值（对齐 contracts.ts APPLICATION_STATUSES 与 App 域
%% validate_lifecycle）。archived 是终态——合法迁移由上层裁决。
-spec validate_lifecycle(binary()) -> ok | {error, invalid_status}.
validate_lifecycle(S) when
    S =:= <<"draft">>; S =:= <<"active">>; S =:= <<"disabled">>; S =:= <<"archived">>
->
    ok;
validate_lifecycle(_) ->
    {error, invalid_status}.

%% System 归属门 + key 行锁：先锁 system，再锁 key，两把锁都拿到且 key 属于该
%% system 且 active 才放行（轮换/撤销共用；镜像 App 域 rotation_application 锁序）。
%% key 存在但归属其他 system → not_found（不泄露他域行存在性）；
%% key 属本 system 但非 active → not_active。
-spec rotation_system(any(), integer(), integer()) -> {ok, binary()} | {error, term()}.
rotation_system(Conn, SystemId, KeyId) ->
    case enterprise_integration_system_repo:lock_tx(Conn, SystemId) of
        {ok, _} ->
            case enterprise_integration_access_key_repo:lock_tx(Conn, KeyId) of
                {ok, #{<<"integration_system_id">> := SystemId} = Row} ->
                    case maps:get(<<"status">>, Row) of
                        <<"active">> -> {ok, maps:get(<<"credential_prefix">>, Row)};
                        _ -> {error, not_active}
                    end;
                {ok, #{<<"integration_system_id">> := _Other}} ->
                    {error, not_found};
                {error, _} = Err ->
                    Err
            end;
        {error, _} = Err ->
            Err
    end.

-spec system_view(map()) -> map().
system_view(Row) ->
    #{
        id => maps:get(<<"id">>, Row),
        name => maps:get(<<"name">>, Row),
        display_name => maps:get(<<"display_name">>, Row),
        status => maps:get(<<"status">>, Row),
        configuration_version => maps:get(<<"configuration_version">>, Row),
        created_at => maps:get(<<"created_at">>, Row),
        updated_at => maps:get(<<"updated_at">>, Row)
    }.
