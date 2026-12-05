-module(enterprise_message_origin_repo).

-moduledoc "企业托管消息的真实 Application origin 仓储层。".
%%%
% enterprise_message_origin_repo 是企业托管消息的**真实 Application origin**
% 账本仓储（FULL-02 / plan-full §3.1「存储必须同时保留真实 Application origin
% （不得只留 Human 痕迹）」；表由 migration 00000140 建立）。
%
%% 一行 = 一条企业托管消息的 origin 事实：
%   * application_id 恒非空（真实调用方 Application，审计 actor 不是 Human）；
%   * sender_kind=human 时 sender_user_id 必填（Human 痕迹与 Application 痕迹
%%    **同时**存在；缺一即 DB CHECK 23514）；
%   * non_e2ee 恒真（企业托管固定非 E2EE）；
%   * 行禁止物理删除（只增不减的 origin 证据）。
%% 与 msg_c2c/msg_c2g 同事务写入（logic 层 message accept 路径），使 origin 与
%% 消息主体原子：要么都在、要么都不在。
%%%

-export([
    tablename/0,
    next_id/0,
    insert_tx/8,
    insert_system_tx/8,
    insert_human_system_tx/8,
    count_for_msg_tx/3,
    find_by_msg_id_tx/2
]).

-include_lib("epgsql/include/epgsql.hrl").

%% BE08（migration 00000307）：origin_kind / integration_system_id 双列追加；
%% App 域既有列零改写（application_id 列仍在，system 行才为 NULL）。
-define(COLUMNS, <<
    "id, conversation_kind, organization_id, application_id, sender_kind,"
    " sender_user_id, non_e2ee, msg_row_id, msg_id, created_at,"
    " origin_kind, integration_system_id"
>>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_message_origin">>).

%% @doc origin 账本命名空间 TSID（固定映射，镜像 enterprise_external_identity_repo）。
-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_message_origin).

%% @doc 事务内写入 origin 行。ConversationKind ∈ direct|group|channel
%% （V3-23 起扩 channel，migration 00000241）；SenderKind ∈
%% application|human（human 必须给 sender_user_id）。形态非法由 DB CHECK 拒绝
%% （归一 {error, invalid_origin}），调用方按内部错误处理（程序错误）。
-spec insert_tx(
    any(),
    direct | group | channel,
    integer(),
    integer(),
    application | human,
    undefined | integer(),
    pos_integer(),
    binary()
) ->
    {ok, map()} | {error, invalid_origin | term()}.
insert_tx(Conn, ConversationKind, OrgId, AppId, SenderKind, SenderUserId, MsgRowId, MsgId) when
    is_integer(OrgId), is_integer(AppId), is_integer(MsgRowId), MsgRowId > 0, is_binary(MsgId)
->
    %% BE08（migration 00000307）：App 行显式落 origin_kind='enterprise_application'
    %% （与该迁移的历史回填同值——App 行为语义零变化，仅补新 NOT NULL 列取值）。
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (id, conversation_kind, organization_id, application_id, sender_kind,"
            "  sender_user_id, non_e2ee, msg_row_id, msg_id, created_at, origin_kind,"
            "  integration_system_id)",
            " VALUES ($1, $2, $3, $4, $5, $6, true, $7, $8, NOW(),"
            "  'enterprise_application', NULL)", " RETURNING ", ?COLUMNS/binary>>,
    Params = [
        next_id(),
        atom_to_binary(ConversationKind, utf8),
        OrgId,
        AppId,
        atom_to_binary(SenderKind, utf8),
        SenderUserId,
        MsgRowId,
        MsgId
    ],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23514">>}} ->
            {error, invalid_origin};
        {error, Reason} ->
            {error, Reason}
    end;
insert_tx(_Conn, _Kind, _OrgId, _AppId, _SenderKind, _SenderUserId, _MsgRowId, _MsgId) ->
    {error, invalid_origin}.

%% BE08：系统来源行写入（surgery A.3 repo 草案）。ApplicationId 位恒 NULL、
%% IntegrationSystemId 必填、sender_user_id 恒 NULL（sender_kind='system'）。
%% display_name 是展示快照，只进 wire origin 与审计 Detail，**不进 origin
%% 账本列**——账本存可验证 ID（integration_system_id 可随时反查注册配置，
%% 避免名称漂移改写历史；human 行同样不落展示名，形态对称）。
%% 形态非法由 DB CHECK 族拒绝（ck_emo_origin_identity / ck_emo_system_no_uid /
%% ck_emo_sender_kind，migration 00000307）→ 归一 {error, invalid_origin}。
-spec insert_system_tx(
    any(),
    direct | group | channel,
    integer(),
    pos_integer(),
    system,
    undefined,
    pos_integer(),
    binary()
) ->
    {ok, map()} | {error, invalid_origin | term()}.
insert_system_tx(Conn, ConversationKind, OrgId, SystemId, system, undefined, MsgRowId, MsgId) when
    is_integer(OrgId),
    is_integer(SystemId),
    SystemId > 0,
    is_integer(MsgRowId),
    MsgRowId > 0,
    is_binary(MsgId)
->
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (id, conversation_kind, organization_id, application_id, sender_kind,"
            "  sender_user_id, non_e2ee, msg_row_id, msg_id, created_at, origin_kind,"
            "  integration_system_id)",
            " VALUES ($1, $2, $3, NULL, 'system', NULL, true, $4, $5, NOW(),"
            "  'integration_system', $6)", " RETURNING ", ?COLUMNS/binary>>,
    Params = [
        next_id(),
        atom_to_binary(ConversationKind, utf8),
        OrgId,
        MsgRowId,
        MsgId,
        SystemId
    ],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23514">>}} ->
            {error, invalid_origin};
        {error, #error{code = <<"23503">>}} ->
            %% fk_emo_integration_system RESTRICT：系统行不存在（程序错误族，
            %% 与 App 路径 23503 处理同形——不静默吞）。
            {error, invalid_origin};
        {error, Reason} ->
            {error, Reason}
    end;
insert_system_tx(_Conn, _Kind, _OrgId, _SystemId, _SenderKind, _SenderUid, _RowId, _MsgId) ->
    {error, invalid_origin}.

%% @doc 计数（诊断/负例用）：本 (org, app) 针对某消息行的 origin 行数。
-spec count_for_msg_tx(any(), integer(), binary()) -> {ok, non_neg_integer()} | {error, term()}.
count_for_msg_tx(Conn, MsgRowId, MsgId) when is_integer(MsgRowId), is_binary(MsgId) ->
    Sql =
        <<"SELECT COUNT(*) AS n FROM ", (tablename())/binary,
            " WHERE msg_row_id = $1 AND msg_id = $2">>,
    case elib_pg:query(Conn, Sql, [MsgRowId, MsgId]) of
        {ok, [#{<<"n">> := N} | _]} -> {ok, N};
        {ok, []} -> {ok, 0};
        {error, Reason} -> {error, Reason}
    end.

%% BE07：ibs_ 域 Human 代发 origin 行——sender_kind='human' + integration_system_id
%% + sender_user_id=解析后的 Human uid（BE08 迁移 307 已备列）。
%% ★已知阻断（A0 升级待裁定）：307 的 ck_emo_system_no_uid 将 uid-NULL 钉在
%% origin_kind 轴（integration_system ⇒ uid NULL），与 human 腿（human 行须
%% 带 uid，ck_emo_human_sender 同构要求）互斥——本函数在现行 schema 下恒被
%% 23514 拒（归一 invalid_origin，fail-closed 零部分写）。ck_emo_human_sender
%% 已完整承载「system 行无 uid」不变式（sender_kind='system' ≠ human ⇒ uid
%% NULL），ck_emo_system_no_uid 为冗余——解除须 migration 309（A0 裁定，本卡
%% 零新增迁移纪律禁擅动）。
-spec insert_human_system_tx(
    any(),
    direct | group | channel,
    integer(),
    pos_integer(),
    human,
    pos_integer(),
    pos_integer(),
    binary()
) ->
    {ok, map()} | {error, invalid_origin | term()}.
insert_human_system_tx(
    Conn, ConversationKind, OrgId, SystemId, human, SenderUid, MsgRowId, MsgId
) when
    is_integer(OrgId),
    is_integer(SystemId),
    SystemId > 0,
    is_integer(SenderUid),
    SenderUid > 0,
    is_integer(MsgRowId),
    MsgRowId > 0,
    is_binary(MsgId)
->
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (id, conversation_kind, organization_id, application_id, sender_kind,"
            "  sender_user_id, non_e2ee, msg_row_id, msg_id, created_at, origin_kind,"
            "  integration_system_id)"
            " VALUES ($1, $2, $3, NULL, 'human', $4, true, $5, $6, NOW(),"
            "  'integration_system', $7)"
            " RETURNING ", ?COLUMNS/binary>>,
    Params = [
        next_id(),
        atom_to_binary(ConversationKind, utf8),
        OrgId,
        SenderUid,
        MsgRowId,
        MsgId,
        SystemId
    ],
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23514">>}} ->
            {error, invalid_origin};
        {error, Reason} ->
            {error, Reason}
    end;
insert_human_system_tx(_Conn, _Kind, _OrgId, _SystemId, _SenderKind, _Uid, _RowId, _MsgId) ->
    {error, invalid_origin}.

%% @doc 按业务消息 ID 反查 origin 行（V3-24 delivered/read 事件归属解析：
%% 企业托管行有 origin（application_id 恒非空），Human/E2EE 行无行 → skip）。
-spec find_by_msg_id_tx(any(), binary()) -> {ok, map()} | {error, term()}.
find_by_msg_id_tx(Conn, MsgId) when is_binary(MsgId) ->
    %% BE11：SELECT 补 origin_kind / integration_system_id（BE08 307 落列但
    %% 本查询未带上——webhook delivered/read 链 origin_ctx B.3 system 分支
    %% 依赖这两列，缺列恒 skip（focused 套件 t08 实证）；App 行两值不变。
    Sql =
        <<
            "SELECT id, conversation_kind, organization_id, application_id, sender_kind,"
            " sender_user_id, msg_row_id, msg_id, origin_kind, integration_system_id FROM ",
            (tablename())/binary,
            " WHERE msg_id = $1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [MsgId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
find_by_msg_id_tx(_Conn, _MsgId) ->
    {error, not_found}.
