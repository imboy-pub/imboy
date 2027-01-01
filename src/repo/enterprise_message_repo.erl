-module(enterprise_message_repo).

-moduledoc "OA 代发消息仓储（EPGZ-04 INT-09/10）—— 企业托管非 E2EE 真源与审计。".
%%%
% EPGZ-04 INT-09/10 OA 代发消息仓储（企业托管非 E2EE 真源 + 审计）。
%
% 零新表复用既有存储（本卡禁建 migration）：
%   * msg_c2c / msg_c2g（迁移 5/6）——服务端明文模式（bot 域同款先例：
%     bot_logic:send_message 直写、e2ee 恒 NULL）。OA 代发不触个人
%     E2EE 路径：不走 msg_c2c_logic:c2c human 链、不写 msg_store_staging；
%     direct 同原事务归档 msg_store 保留正文，payload 顶层无 e2ee 键。
%   * enterprise_audit_event（迁移 119，append-only）——OA 代发事实审计：
%     actor_role='enterprise_application'（审计 actor 是 Application，
%     不伪造成 Human），detail jsonb 持久化 sender_kind / sender_user_id /
%     origin_kind / origin_application_id（列级可查询断言）。
%
% payload 列 = 消息 payload 子对象 JSON（同 human 链存储形态：
% msg_c2c_logic 经 message_policy:encode_payload 落同一形态），origin
% 元数据放 payload 顶层 <<"origin">> 键——A6 Flutter 按 payload.origin
% 渲染「OA 代发 + 非 E2EE」标记，未知字段对旧客户端无害。
%%%

-export([
    find_active_principal_tx/2,
    insert_direct_tx/6,
    insert_group_tx/6,
    insert_system_group_tx/6,
    group_recipients_for_message_tx/3,
    insert_audit_tx/4,
    find_direct_tx/2,
    find_group_tx/2,
    find_audit_tx/3
]).

-include_lib("epgsql/include/epgsql.hrl").

%%%===================================================================
%%% msg_c2c / msg_c2g 服务端明文行
%%%===================================================================

%% Lock account state through message commit; service/bot account types remain valid.
-spec find_active_principal_tx(any(), pos_integer()) ->
    {ok, pos_integer()} | {error, term()}.
find_active_principal_tx(Conn, UserId) ->
    Sql = <<"SELECT id FROM \"user\" WHERE id=$1 AND status=1 FOR SHARE">>,
    case elib_pg:query(Conn, Sql, [UserId]) of
        {ok, [#{<<"id">> := Id} | _]} -> {ok, Id};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc OA 代发 direct 消息（同 tx）：
%%   FromId —— human 模式=解析后内部 uid；application 模式=principal user
%%   ToId   —— 收件人解析后内部 uid
%%   e2ee 恒 NULL（企业托管非 E2EE；不写 sender_did——服务端主体无设备）。
-spec insert_direct_tx(
    any(), binary(), integer(), integer(), binary(), map()
) ->
    {ok, pos_integer()} | {error, term()}.
insert_direct_tx(Conn, MsgId, FromId, ToId, MsgType, Payload) ->
    RowId = next_id(msg_c2c),
    Sql =
        <<
            %% R03/D04：accepted_at 与 server_ts 同事务 PG 时钟（NOW()）——
            %% OA 代发的首次持久接受时刻，archive_direct_tx 读回后随行归档。
            "INSERT INTO msg_c2c (id, from_id, to_id, msg_id, msg_type, e2ee, payload,"
            " server_ts, created_at, accepted_at, conv_seq)"
            " VALUES ($1,$2,$3,$4,$5,NULL,$6::jsonb,NOW(),NOW(),NOW(),$7)"
        >>,
    case
        personal_message_order_repo:execute_formal_tx(
            Conn,
            FromId,
            ToId,
            MsgId,
            Sql,
            [RowId, FromId, ToId, MsgId, MsgType, jsone:encode(Payload)]
        )
    of
        {ok, _} ->
            archive_direct_tx(Conn, MsgId),
            {ok, RowId}
    end.

%% Read the formal row on this connection: DB times and trusted sequence must
%% exactly match acceptance. An archive failure rolls back origin/audit/idem too.
archive_direct_tx(Conn, MsgId) ->
    Sql = <<"SELECT *,payload::text AS payload FROM msg_c2c WHERE msg_id=$1">>,
    case elib_pg:query(Conn, Sql, [MsgId]) of
        {ok, [Row]} -> msg_archive_repo:archive_tx(Conn, Row#{<<"type">> => <<"c2c">>});
        {ok, _} -> throw({rollback, accepted_message_missing});
        {error, Reason} -> throw({rollback, Reason})
    end.

%% @doc OA 代发 group 消息（同 tx）：ToId=群 id（msg_c2g 语义：to_id=群）。
-spec insert_group_tx(
    any(), binary(), integer(), integer(), binary(), map()
) ->
    {ok, pos_integer()} | {error, term()}.
insert_group_tx(Conn, MsgId, FromId, GroupId, MsgType, Payload) ->
    case lock_pg_group_owner(Conn, GroupId) of
        ok -> insert_pg_group(Conn, MsgId, FromId, GroupId, MsgType, Payload);
        {error, _} = Error -> Error
    end.

insert_pg_group(Conn, MsgId, FromId, GroupId, MsgType, Payload) ->
    RowId = next_id(msg_c2g),
    Sql =
        <<
            %% R03/D04：accepted_at 与 server_ts 同事务 PG 时钟（NOW()）。
            "INSERT INTO msg_c2g (id, topic_id, from_id, to_id, msg_id, msg_type, e2ee,"
            " payload, mentions, server_ts, created_at, accepted_at)"
            " VALUES ($1,0,$2,$3,$4,$5,NULL,$6::jsonb,'[]'::jsonb,NOW(),NOW(),NOW())"
        >>,
    case
        elib_pg:query(Conn, Sql, [RowId, FromId, GroupId, MsgId, MsgType, jsone:encode(Payload)])
    of
        {ok, _} -> {ok, RowId};
        {error, Reason} -> {error, Reason}
    end.

%% The signed system path receives the same PG sequence, recipient snapshot,
%% timeline and history materialization as the ordinary accepted group message.
-spec insert_system_group_tx(pid(), binary(), pos_integer(), pos_integer(), binary(), map()) ->
    {ok, pos_integer()} | {error, term()}.
insert_system_group_tx(Conn, MsgId, From, Group, Kind, Body) ->
    case lock_pg_group_owner(Conn, Group) of
        ok -> insert_pg_system_group(Conn, MsgId, From, Group, Kind, Body);
        {error, _} = Error -> Error
    end.

%% Global nonce authority may still be PG while this particular group has
%% committed its Journal fence. Serialize on the same group row used by
%% activation preparation, then inspect the fence under that lock. No legacy
%% raw row or success receipt for an owned (or unverified) group.
lock_pg_group_owner(Conn, Group) ->
    case elib_pg:query(Conn, <<"SELECT id FROM public.\"group\" WHERE id=$1 FOR UPDATE">>, [Group]) of
        {ok, [#{<<"id">> := Group}]} ->
            case msg_journal_c2g_cutover_repo:group_epoch_tx(Conn, Group) of
                unowned -> ok;
                {ok, _} -> {error, group_not_pg_owned}
            end;
        {ok, _} -> {error, group_not_pg_owned};
        {error, _} = Error -> Error
    end.

insert_pg_system_group(Conn, MsgId, From, Group, Kind, Body) ->
    case system_group_recipients(Conn, Group) of
        {ok, []} ->
            {error, no_recipients};
        {ok, Recipients} when length(Recipients) =< 5000 ->
            write_system_group(Conn, MsgId, From, Group, Kind, Body, Recipients);
        {ok, _} ->
            {error, group_recipient_limit};
        {error, _} = Error ->
            Error
    end.

system_group_recipients(Conn, Group) ->
    Access = micro_community_access_repo:predicate_sql(<<"g.id">>, <<"gm.user_id">>),
    Sql = <<
        "SELECT gm.user_id FROM public.\"group\" g"
        " JOIN public.workspace w ON w.id=g.workspace_id"
        " JOIN public.group_member gm ON gm.group_id=g.id AND gm.status=1"
        " JOIN public.workspace_member wm ON wm.workspace_id=w.id AND wm.user_id=gm.user_id"
        " JOIN public.organization_member om ON om.organization_id=w.organization_id AND om.user_id=gm.user_id"
        " JOIN public.\"user\" u ON u.id=gm.user_id"
        " WHERE g.id=$1 AND g.status=1 AND w.status='active' AND wm.status='active'"
        " AND om.status='active' AND u.account_type=0 AND u.status=1 AND ",
        Access/binary,
        " ORDER BY gm.user_id LIMIT 5001"
    >>,
    case elib_pg:query(Conn, Sql, [Group]) of
        {ok, Rows} -> {ok, [User || #{<<"user_id">> := User} <- Rows]};
        {error, _} = Error -> Error
    end.

write_system_group(Conn, MsgId, From, Group, Kind, Body, Users) ->
    ConvKey = msg_archive_repo:conv_key(<<"c2g">>, From, Group),
    {ok, [#{<<"seq">> := Seq}]} = elib_pg:query(
        Conn,
        <<
            "INSERT INTO public.msg_store_seq(conv_key,seq) VALUES ($1,1)"
            " ON CONFLICT (conv_key) DO UPDATE SET seq=public.msg_store_seq.seq + 1 RETURNING seq"
        >>,
        [ConvKey]
    ),
    At = elib_dt:now(),
    Snapshot = snapshot_group_recipients(Conn, MsgId, From, Group, Seq, Users, At),
    RowId = next_id(msg_c2g),
    Stage = #{
        msg_id => MsgId,
        from_id => From,
        to_id => Group,
        to_id_list => Users,
        created_at => At,
        accepted_at => At,
        conv_seq => Seq,
        msg_type => Kind,
        e2ee => null,
        journal_row_id => RowId
    },
    ok = msg_c2g_repo:write_staged_msg_tx(
        Conn, Stage, undefined, Snapshot, jsone:encode(Body), Group
    ),
    {ok, Row} = find_group_tx(Conn, MsgId),
    ok = msg_archive_repo:archive_tx(Conn, Row#{
        <<"type">> => <<"c2g">>,
        <<"conv_seq">> => Seq,
        <<"accepted_at">> => At,
        <<"payload">> => jsone:encode(Body)
    }),
    {ok, RowId}.

snapshot_group_recipients(Conn, MsgId, From, Group, Seq, Users, At) ->
    Sql = <<
        "INSERT INTO public.msg_c2g_recipient_snapshot"
        " (msg_id,from_id,to_gid,conv_seq,recipient_uids,created_at)"
        " VALUES ($1,$2,$3,$4,$5,$6) RETURNING msg_id,from_id,to_gid,conv_seq,recipient_uids"
    >>,
    {ok, [Snapshot]} = elib_pg:query(Conn, Sql, [MsgId, From, Group, Seq, Users, At]),
    Snapshot.

-spec group_recipients_for_message_tx(any(), pos_integer(), binary()) ->
    {ok, map()} | {error, term()}.
group_recipients_for_message_tx(Conn, Group, MsgId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT conv_seq,recipient_uids FROM public.msg_c2g_recipient_snapshot"
                " WHERE msg_id=$1"
            >>,
            [MsgId]
        )
    of
        {ok, [#{<<"recipient_uids">> := AtAccept} = Snapshot]} ->
            case system_group_recipients(Conn, Group) of
                {ok, Current} ->
                    Eligible = ordsets:intersection(
                        ordsets:from_list(AtAccept), ordsets:from_list(Current)
                    ),
                    {ok, Snapshot#{<<"recipient_uids">> := Eligible}};
                {error, _} = Error ->
                    Error
            end;
        {ok, []} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.

%%%===================================================================
%%% enterprise_audit_event（append-only 审计真源）
%%%===================================================================

%% @doc OA 代发审计行。Detail 含 origin_kind/origin_application_id/sender_kind/
%% sender_user_id/msg_id（origin_application_id 列级断言点）。
%% actor_role='enterprise_application'：审计 actor 是 Application（principal
%% 可空，仅审计锚点）。resource_type ∈ msg_c2c|msg_c2g。
-spec insert_audit_tx(any(), integer(), map(), map()) ->
    {ok, pos_integer()} | {error, term()}.
insert_audit_tx(Conn, OrgId, Keys, Detail) ->
    EventId = next_id(enterprise_audit_event),
    Sql =
        <<
            "INSERT INTO enterprise_audit_event (id, organization_id, resource_type,"
            " resource_id, action, business_identity_id, actor_user_id, actor_role,"
            " detail, created_at)"
            " VALUES ($1,$2,$3,$4,$5,NULL,$6,'enterprise_application',$7::jsonb,NOW())"
        >>,
    ResourceType = maps:get(resource_type, Keys, <<"msg_c2c">>),
    ResourceId = maps:get(resource_id, Keys, null),
    Action = maps:get(action, Keys, <<"message.enterprise.accepted">>),
    ActorUserId = maps:get(actor_user_id, Keys, null),
    case
        elib_pg:query(Conn, Sql, [
            EventId,
            OrgId,
            ResourceType,
            ResourceId,
            Action,
            ActorUserId,
            jsone:encode(Detail)
        ])
    of
        {ok, _} -> {ok, EventId};
        {error, Reason} -> {error, Reason}
    end.

%%%===================================================================
%%% 查询（消费方断言 / A0 W4 展示用）
%%%===================================================================

-spec find_direct_tx(any(), binary()) -> {ok, map()} | {error, not_found}.
find_direct_tx(Conn, MsgId) ->
    Sql =
        <<
            "SELECT id, from_id, to_id, msg_id, msg_type, e2ee, payload::text AS payload,"
            " server_ts, created_at FROM msg_c2c WHERE msg_id = $1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [MsgId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, _} -> {error, not_found}
    end.

-spec find_group_tx(any(), binary()) -> {ok, map()} | {error, not_found}.
find_group_tx(Conn, MsgId) ->
    Sql =
        <<
            "SELECT id, topic_id, from_id, to_id, msg_id, msg_type, e2ee, payload::text AS payload,"
            " server_ts, created_at FROM msg_c2g WHERE msg_id = $1 LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [MsgId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, _} -> {error, not_found}
    end.

%% @doc 按 (org, resource_type, resource_id) 取审计行——origin_application_id
%% 持久化断言的列级查询入口。
-spec find_audit_tx(any(), integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
find_audit_tx(Conn, OrgId, ResourceId) ->
    Sql =
        <<
            "SELECT id, resource_type, resource_id, action, actor_user_id, actor_role,"
            " detail::text AS detail, created_at FROM enterprise_audit_event"
            " WHERE organization_id = $1 AND resource_id = $2 ORDER BY created_at"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, ResourceId]) of
        {ok, Rows} when is_list(Rows) -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

next_id(Name) ->
    elib_tsid:generate(Name).
