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
    find_by_msg_id_tx/2,
    project_c2c_tx/3,
    project_c2g_tx/5,
    project_channel_tx/6,
    find_direct_read_origin_tx/4,
    find_group_read_target_tx/5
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
%% The WAL projection checkpoint and this ledger share one PG transaction.
-spec project_c2c_tx(epgsql:connection(), map(), insert | verify) -> ok | {error, term()}.
project_c2c_tx(
    Conn,
    #{
        <<"msg_id">> := MsgId,
        <<"from_id">> := From,
        <<"to_id">> := To,
        <<"enterprise_attribution">> := #{
            <<"organization_id">> := Org,
            <<"source_kind">> := Domain,
            <<"source_id">> := Source,
            <<"sender_kind">> := Kind,
            <<"row_id">> := RowId
        }
    },
    Mode
) ->
    User =
        case Kind of
            <<"human">> -> From;
            _ -> null
        end,
    Expected = (origin_snapshot(Org, Domain, Source, Kind, RowId, User))#{
        <<"journal_from_id">> => From, <<"journal_to_id">> => To
    },
    project_origin(Conn, MsgId, Expected, Mode);
project_c2c_tx(_, _, _) ->
    ok.

-spec project_c2g_tx(epgsql:connection(), binary(), pos_integer(), pos_integer(), map()) ->
    ok | {error, term()}.
project_c2g_tx(Conn, MsgId, From, Group, #{
    <<"organization_id">> := Org,
    <<"source_kind">> := Domain,
    <<"source_id">> := Source,
    <<"sender_kind">> := <<"human">>,
    <<"row_id">> := RowId
}) ->
    Expected = (origin_snapshot(Org, Domain, Source, <<"human">>, RowId, From))#{
        <<"conversation_kind">> := <<"group">>,
        <<"journal_from_id">> => From,
        <<"journal_to_id">> => Group
    },
    project_origin(Conn, MsgId, Expected, insert);
project_c2g_tx(Conn, MsgId, From, Group, #{
    <<"organization_id">> := Org,
    <<"source_kind">> := <<"integration_system">>,
    <<"source_id">> := Source,
    <<"sender_kind">> := <<"system">>,
    <<"row_id">> := RowId,
    <<"display_name">> := Display,
    <<"correlation_id">> := Correlation
} = Attribution) when map_size(Attribution) =:= 7, is_integer(Org), Org > 0,
        is_integer(Source), Source > 0, is_integer(From), From > 0,
        is_integer(Group), Group > 0, is_integer(RowId), RowId > 0,
        is_binary(Display), byte_size(Display) > 0, byte_size(Display) =< 256 ->
    case enterprise_internal_idempotency:valid_key(Correlation) of
        true ->
            Expected = (origin_snapshot(Org, <<"integration_system">>, Source, <<"system">>, RowId, null))#{
                <<"conversation_kind">> := <<"group">>, <<"journal_from_id">> => From,
                <<"journal_to_id">> => Group
            },
            Detail = #{<<"msg_id">> => MsgId, <<"origin_kind">> => <<"integration_system">>,
                <<"origin_application_id">> => null, <<"integration_system_id">> => Source,
                <<"display_name">> => Display, <<"sender_kind">> => <<"system">>,
                <<"sender_user_id">> => null, <<"resource_type">> => <<"msg_c2g">>,
                <<"correlation_id">> => Correlation},
            project_system_c2g_origin(Conn, MsgId, Org, RowId, Expected, Detail);
        false -> {error, invalid_origin}
    end;
project_c2g_tx(_, _, _, _, _) ->
    {error, invalid_origin}.

%% Origin, accepted audit and projection checkpoint share the caller's
%% transaction. On replay require the exact existing row and audit; never
%% append a second acceptance event or silently repair a mismatched one.
project_system_c2g_origin(Conn, MsgId, Org, RowId, Expected, Detail) ->
    case find_projected_origin(Conn, MsgId, Expected) of
        {ok, Stored} ->
            case maps:with(maps:keys(Expected), Stored) of
                Expected -> verify_system_c2g_audit(Conn, Org, RowId, Detail);
                _ -> {error, enterprise_origin_conflict}
            end;
        {error, not_found} ->
            case insert_projected_origin(Conn, MsgId, Expected) of
                {ok, _} ->
                    case enterprise_message_repo:insert_audit_tx(Conn, Org,
                            #{resource_type => <<"msg_c2g">>, resource_id => RowId,
                              action => <<"message.enterprise.accepted">>, actor_user_id => null}, Detail) of
                        {ok, _} -> ok;
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end.

verify_system_c2g_audit(Conn, Org, RowId, Detail) ->
    Sql = <<"SELECT actor_user_id, actor_role, detail::text AS detail"
        " FROM public.enterprise_audit_event WHERE organization_id=$1 AND resource_type='msg_c2g'"
        " AND resource_id=$2 AND action='message.enterprise.accepted' LIMIT 2">>,
    case elib_pg:query(Conn, Sql, [Org, RowId]) of
        {ok, [#{<<"actor_user_id">> := null, <<"actor_role">> := <<"enterprise_application">>,
                <<"detail">> := Json}]} ->
            try jsone:decode(Json) of
                Detail -> ok;
                _ -> {error, enterprise_origin_audit_conflict}
            catch error:_ -> {error, enterprise_origin_audit_conflict} end;
        {ok, _} -> {error, enterprise_origin_audit_conflict};
        {error, _} = Error -> Error
    end.

-spec project_channel_tx(
    epgsql:connection(), binary(), pos_integer(), pos_integer(), pos_integer(), map()
) ->
    ok | {error, term()}.
project_channel_tx(Conn, MsgId, RowId, From, Channel, #{
    <<"organization_id">> := Org,
    <<"source_kind">> := Domain,
    <<"source_id">> := Source,
    <<"sender_kind">> := <<"human">>
}) ->
    Expected = (origin_snapshot(Org, Domain, Source, <<"human">>, RowId, From))#{
        <<"conversation_kind">> := <<"channel">>,
        <<"journal_from_id">> => From,
        <<"journal_to_id">> => Channel
    },
    project_origin(Conn, MsgId, Expected, insert);
project_channel_tx(_, _, _, _, _, _) ->
    {error, invalid_origin}.

project_origin(Conn, MsgId, Expected, Mode) ->
    case find_projected_origin(Conn, MsgId, Expected) of
        {ok, Stored} ->
            case maps:with(maps:keys(Expected), Stored) of
                Expected -> ok;
                _ -> {error, enterprise_origin_conflict}
            end;
        {error, not_found} when Mode =:= insert ->
            case insert_projected_origin(Conn, MsgId, Expected) of
                {ok, _} -> ok;
                Error -> Error
            end;
        Error ->
            Error
    end.

find_projected_origin(Conn, MsgId, #{<<"conversation_kind">> := Kind, <<"msg_row_id">> := RowId}) when
    Kind =:= <<"group">>; Kind =:= <<"channel">>
->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, ", journal_projected, journal_from_id, journal_to_id FROM ",
            (tablename())/binary,
            " WHERE conversation_kind=$3 AND (msg_row_id=$1 OR msg_id=$2) LIMIT 2">>,
    case elib_pg:query(Conn, Sql, [RowId, MsgId, Kind]) of
        {ok, [#{<<"msg_id">> := MsgId} = Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {ok, _} -> {error, enterprise_origin_conflict};
        {error, _} = Error -> Error
    end;
find_projected_origin(Conn, MsgId, _) ->
    find_origin_tx(Conn, MsgId, <<", journal_projected, journal_from_id, journal_to_id">>).

origin_snapshot(Org, Domain, Source, Kind, RowId, User) ->
    SourceFields =
        case Domain of
            <<"application">> ->
                #{
                    <<"origin_kind">> => <<"enterprise_application">>,
                    <<"application_id">> => Source,
                    <<"integration_system_id">> => null
                };
            <<"integration_system">> ->
                #{
                    <<"origin_kind">> => Domain,
                    <<"application_id">> => null,
                    <<"integration_system_id">> => Source
                }
        end,
    SourceFields#{
        <<"organization_id">> => Org,
        <<"conversation_kind">> => <<"direct">>,
        <<"sender_kind">> => Kind,
        <<"msg_row_id">> => RowId,
        <<"sender_user_id">> => User,
        <<"journal_projected">> => true
    }.

insert_projected_origin(Conn, MsgId, #{
    <<"organization_id">> := Org,
    <<"sender_kind">> := Kind,
    <<"sender_user_id">> := User,
    <<"msg_row_id">> := RowId,
    <<"origin_kind">> := Origin,
    <<"application_id">> := App,
    <<"integration_system_id">> := System,
    <<"journal_from_id">> := From,
    <<"journal_to_id">> := To,
    <<"conversation_kind">> := Conversation
}) ->
    Sql =
        <<"INSERT INTO ", (tablename())/binary,
            " (id,conversation_kind,organization_id,application_id,sender_kind,sender_user_id,"
            "non_e2ee,msg_row_id,msg_id,created_at,origin_kind,integration_system_id,"
            "journal_projected,journal_from_id,journal_to_id)"
            " VALUES ($1,$12,$2,$3,$4,$5,true,$6,$7,NOW(),$8,$9,true,$10,$11) RETURNING id">>,
    case
        elib_pg:query(Conn, Sql, [
            next_id(), Org, App, Kind, User, RowId, MsgId, Origin, System, From, To, Conversation
        ])
    of
        {ok, [Row]} -> {ok, Row};
        {ok, _} -> {error, insert_empty_result};
        {error, _} = Error -> Error
    end.

-spec find_by_msg_id_tx(any(), binary()) -> {ok, map()} | {error, term()}.
find_by_msg_id_tx(Conn, MsgId) when is_binary(MsgId) ->
    find_origin_tx(Conn, MsgId, <<>>);
find_by_msg_id_tx(_Conn, _MsgId) ->
    {error, not_found}.

find_origin_tx(Conn, MsgId, ProjectionColumn) ->
    Sql = <<
        "SELECT id, conversation_kind, organization_id, application_id, sender_kind,"
        " sender_user_id, msg_row_id, msg_id, origin_kind, integration_system_id",
        ProjectionColumn/binary,
        " FROM ",
        (tablename())/binary,
        " WHERE msg_id = $1 LIMIT 1"
    >>,
    case elib_pg:query(Conn, Sql, [MsgId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% A wire message ID is scoped to a conversation. Only the origin's exact
%% business row can authorize a direct read webhook.
-spec find_direct_read_origin_tx(pid(), binary(), integer(), integer()) ->
    {ok, map()} | {error, term()}.
find_direct_read_origin_tx(Conn, MsgId, Sender, Reader) ->
    %% Classify existence and origin in the same snapshot. The read Action and
    %% its message are projected on independently checkpointed partitions.
    Sql = <<
        "WITH target AS ("
        "SELECT id FROM public.msg_c2c WHERE msg_id=$1 AND from_id=$2 AND to_id=$3 "
        "UNION SELECT id FROM public.msg_store_staging WHERE type='c2c' AND msg_id=$1 AND from_id=$2 AND to_id=$3"
        "), origin AS ("
        "SELECT o.conversation_kind,o.organization_id,o.application_id,o.msg_row_id,"
        "o.origin_kind,o.integration_system_id FROM ",
        (tablename())/binary,
        " o "
        "WHERE o.conversation_kind='direct' AND o.msg_id=$1 "
        "AND ((NOT o.journal_projected AND EXISTS (SELECT 1 FROM target t WHERE t.id=o.msg_row_id))"
        "OR (o.journal_projected AND o.journal_from_id=$2 AND o.journal_to_id=$3)) LIMIT 2"
        ") SELECT origin.*, origin.msg_row_id IS NOT NULL OR EXISTS (SELECT 1 FROM target) OR EXISTS ("
        "SELECT 1 FROM public.msg_store WHERE chat_type='c2c' AND msg_id=$1 AND from_id=$2 AND to_id=$3"
        ") AS target_projected FROM (SELECT 1) AS probe LEFT JOIN origin ON true"
    >>,
    case elib_pg:query(Conn, Sql, [MsgId, Sender, Reader]) of
        {ok, [#{<<"target_projected">> := false}]} ->
            {error, read_target_not_projected};
        {ok, [#{<<"target_projected">> := true, <<"msg_row_id">> := null}]} ->
            {error, not_found};
        {ok, [#{<<"target_projected">> := true} = Row]} ->
            {ok, maps:remove(<<"target_projected">>, Row)};
        {ok, _} ->
            {error, ambiguous_read_origin};
        {error, _} = Error ->
            Error
    end.

%% Match the exact delivered business row before resolving its optional origin.
-spec find_group_read_target_tx(pid(), binary(), integer(), integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
find_group_read_target_tx(Conn, MsgId, Group, Reader, ActionSeq) ->
    Sql = <<
        "SELECT o.conversation_kind,o.organization_id,o.application_id,o.msg_row_id,"
        " o.origin_kind,o.integration_system_id FROM public.msg_c2g_timeline t "
        "JOIN public.msg_c2g m ON m.msg_id=t.msg_id AND m.created_at=t.created_at AND m.to_id=t.to_gid "
        "LEFT JOIN ",
        (tablename())/binary,
        " o ON o.conversation_kind='group' "
        "AND o.msg_id=m.msg_id AND o.msg_row_id=m.id "
        "WHERE t.msg_id=$1 AND t.to_gid=$2 AND t.to_uid=$3 AND t.conv_seq<$4 LIMIT 2"
    >>,
    case elib_pg:query(Conn, Sql, [MsgId, Group, Reader, ActionSeq]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, group_read_target_not_projected};
        {ok, _} -> {error, ambiguous_read_origin};
        {error, _} = Error -> Error
    end.
