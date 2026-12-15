-module(organization_direct_conversation_repo).
-moduledoc "PostgreSQL persistence for organization-scoped direct conversations.".

-export([active_humans_tx/4, find_or_insert_tx/4, actor_eligible/2, list_for/4]).
-export([pair_organization/3, shared_active_organization/2]).
-export([conversation_peer/3, history_page/5, search_page/6, mark_read/8]).
-export([message_action/7]).

-spec active_humans_tx(pid(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
active_humans_tx(Conn, Org, First, Second) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT id FROM public.organization WHERE id=$1 AND status='active' FOR SHARE">>,
            [Org]
        )
    of
        {ok, [_]} ->
            Sql = eligible_sql(<<"IN ($2,$3)">>, <<" FOR SHARE OF m,u">>),
            case elib_pg:query(Conn, Sql, [Org, First, Second]) of
                {ok, Rows} -> {ok, length(Rows) =:= 2};
                {error, _} = Error -> Error
            end;
        {ok, []} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end.

%% @doc Both users are active eligible Human members of one active organization.
%% Used to authorize Olm key claims for organization direct conversations; no
%% friendship is required.
-spec shared_active_organization(integer(), integer()) -> boolean().
shared_active_organization(Uid1, Uid2) when
    is_integer(Uid1), Uid1 > 0, is_integer(Uid2), Uid2 > 0, Uid1 =/= Uid2
->
    Sql = <<
        "SELECT 1 FROM public.organization o",
        " JOIN public.organization_member m1 ON m1.organization_id=o.id",
        "  AND m1.user_id=$1 AND m1.status='active'",
        " JOIN public.organization_member m2 ON m2.organization_id=o.id",
        "  AND m2.user_id=$2 AND m2.status='active'",
        " WHERE o.status='active'",
        " AND EXISTS (SELECT 1 FROM public.\"user\" u1 WHERE u1.id=$1",
        "  AND u1.status=1 AND u1.account_type=0)",
        " AND EXISTS (SELECT 1 FROM public.\"user\" u2 WHERE u2.id=$2",
        "  AND u2.status=1 AND u2.account_type=0)",
        " AND NOT EXISTS (SELECT 1 FROM public.workspace_member wm",
        "  JOIN public.workspace w ON w.id=wm.workspace_id",
        "  WHERE w.organization_id=o.id AND wm.user_id=$1 AND wm.status='active'",
        "  HAVING bool_and(wm.role='guest'))",
        " AND NOT EXISTS (SELECT 1 FROM public.workspace_member wm",
        "  JOIN public.workspace w ON w.id=wm.workspace_id",
        "  WHERE w.organization_id=o.id AND wm.user_id=$2 AND wm.status='active'",
        "  HAVING bool_and(wm.role='guest'))",
        " LIMIT 1"
    >>,
    try elib_pg:query(Sql, [Uid1, Uid2]) of
        {ok, [_ | _]} -> true;
        _ -> false
    catch
        _:_ -> false
    end;
shared_active_organization(_, _) ->
    false.

%% @doc Read-path twin of active_humans_tx/4 for one user, without row locks.
-spec actor_eligible(pos_integer(), pos_integer()) -> {ok, boolean()} | {error, term()}.
actor_eligible(Org, User) ->
    case
        elib_pg:query(<<"SELECT id FROM public.organization WHERE id=$1 AND status='active'">>, [
            Org
        ])
    of
        {ok, [_]} ->
            case elib_pg:query(eligible_sql(<<"= $2">>, <<>>), [Org, User]) of
                {ok, Rows} -> {ok, length(Rows) =:= 1};
                {error, _} = Error -> Error
            end;
        {ok, []} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end.

%% Workspace membership is not required. A member whose every active
%% workspace membership in this organization is the guest role is an
%% external visitor and takes no part in a direct conversation.
eligible_sql(Users, Lock) ->
    <<
        "SELECT m.user_id FROM public.organization_member m",
        " JOIN public.\"user\" u ON u.id=m.user_id",
        " WHERE m.organization_id=$1 AND m.user_id ",
        Users/binary,
        " AND m.status='active' AND u.status=1 AND u.account_type=0",
        " AND NOT EXISTS (",
        "SELECT 1 FROM public.workspace_member wm",
        " JOIN public.workspace w ON w.id=wm.workspace_id",
        " WHERE w.organization_id=m.organization_id AND wm.user_id=m.user_id",
        " AND wm.status='active' HAVING bool_and(wm.role='guest'))",
        " ORDER BY m.user_id",
        Lock/binary
    >>.

-spec find_or_insert_tx(pid(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | {error, term()}.
find_or_insert_tx(Conn, Org, First, Second) ->
    case fetch_id(Conn, Org, First, Second) of
        {ok, undefined} -> insert(Conn, Org, First, Second);
        Existing -> Existing
    end.

insert(Conn, Org, First, Second) ->
    Id = elib_tsid:generate(organization_direct_conversation),
    Sql =
        <<
            "INSERT INTO public.organization_direct_conversation(organization_id,user_id_low,user_id_high,id)"
            " VALUES ($1,$2,$3,$4) ON CONFLICT (organization_id,user_id_low,user_id_high)"
            " DO NOTHING RETURNING id"
        >>,
    case elib_pg:query(Conn, Sql, [Org, First, Second, Id]) of
        {ok, [#{<<"id">> := Id}]} ->
            {ok, Id};
        {ok, []} ->
            %% A competing committed insert is visible to the next statement.
            case fetch_id(Conn, Org, First, Second) of
                {ok, undefined} -> {error, missing_conflicting_conversation};
                Found -> Found
            end;
        {error, _} = Error ->
            Error
    end.

fetch_id(Conn, Org, First, Second) ->
    Sql =
        <<
            "SELECT id FROM public.organization_direct_conversation"
            " WHERE organization_id=$1 AND user_id_low=$2 AND user_id_high=$3"
        >>,
    case elib_pg:query(Conn, Sql, [Org, First, Second]) of
        {ok, [#{<<"id">> := Id}]} -> {ok, Id};
        {ok, []} -> {ok, undefined};
        {error, _} = Error -> Error
    end.

%% @doc Organization that owns conversation `Conv` when `Low`/`High` are exactly
%% its two participants; `not_found` otherwise (including a mismatched pair).
-spec pair_organization(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | not_found | {error, term()}.
pair_organization(Conv, Low, High) when
    is_integer(Conv), Conv > 0, is_integer(Low), Low > 0, is_integer(High), High > Low
->
    Sql =
        <<
            "SELECT organization_id FROM public.organization_direct_conversation",
            " WHERE id=$1 AND user_id_low=$2 AND user_id_high=$3"
        >>,
    case elib_pg:query(Sql, [Conv, Low, High]) of
        {ok, [#{<<"organization_id">> := Org}]} when is_integer(Org), Org > 0 -> {ok, Org};
        {ok, []} -> not_found;
        {error, _} = Error -> Error
    end;
pair_organization(_, _, _) ->
    not_found.

%% @doc Peer of `User` in conversation `Conv` owned by `Org`.
-spec conversation_peer(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | not_found | {error, term()}.
conversation_peer(Org, Conv, User) when
    is_integer(Org), Org > 0, is_integer(Conv), Conv > 0, is_integer(User), User > 0
->
    Sql =
        <<
            "SELECT CASE WHEN c.user_id_low=$3 THEN c.user_id_high ELSE c.user_id_low END AS peer_user_id",
            " FROM public.organization_direct_conversation c",
            " WHERE c.organization_id=$1 AND c.id=$2 AND $3 IN (c.user_id_low,c.user_id_high)"
        >>,
    case elib_pg:query(Sql, [Org, Conv, User]) of
        {ok, [#{<<"peer_user_id">> := Peer}]} when is_integer(Peer), Peer > 0 -> {ok, Peer};
        {ok, []} -> not_found;
        {error, _} = Error -> Error;
        _ -> not_found
    end;
conversation_peer(_, _, _) ->
    not_found.

%% @doc One page of organization direct messages in conv_seq order. `SinceMs`
%% is the caller's visibility start in milliseconds or `unbounded` (null).
-spec history_page(
    pos_integer(), binary(), non_neg_integer(), pos_integer(), integer() | unbounded
) -> {ok, [map()]} | {error, term()}.
history_page(Conv, ConvKey, AfterSeq, Limit, SinceMs) when
    is_integer(Conv),
    Conv > 0,
    is_binary(ConvKey),
    is_integer(AfterSeq),
    AfterSeq >= 0,
    is_integer(Limit),
    Limit > 0
->
    SinceParam =
        case SinceMs of
            unbounded -> null;
            Ms when is_integer(Ms) -> Ms
        end,
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"m">>, <<"0">>),
    Sql =
        <<
            "SELECT m.msg_id, m.chat_type, m.conv_seq, m.msg_type, m.from_id, m.to_id,",
            " m.group_id, m.e2ee, m.sender_did, m.payload, m.created_at, m.server_ts,",
            " m.accepted_at, m.conversation_kind, m.conversation_id",
            " FROM public.msg_store m",
            " WHERE m.chat_type='c2c' AND m.conversation_kind='organization_direct'",
            " AND m.conversation_id=$1::bigint AND m.conv_key=$2",
            " AND m.conv_seq > $3::bigint",
            " AND (m.expire_at IS NULL OR m.expire_at > NOW())",
            " AND ($5::bigint IS NULL OR m.accepted_at >= to_timestamp($5::double precision/1000.0))",
            " AND ",
            Visible/binary,
            " ORDER BY m.conv_seq ASC LIMIT $4::int"
        >>,
    case elib_pg:query(Sql, [Conv, ConvKey, AfterSeq, Limit, SinceParam]) of
        {ok, Rows} -> {ok, Rows};
        {error, _} = Error -> Error
    end;
history_page(_, _, _, _, _) ->
    {error, invalid_request}.

%% @doc Search one organization direct conversation (plaintext rows only) and
%% return the page plus the total matching count.
-spec search_page(
    pos_integer(), binary(), binary(), integer() | unbounded, pos_integer(), non_neg_integer()
) -> {ok, [map()], non_neg_integer()} | {error, term()}.
search_page(Conv, ConvKey, Keyword, SinceMs, Limit, Offset) when
    is_integer(Conv),
    Conv > 0,
    is_binary(ConvKey),
    is_binary(Keyword),
    byte_size(Keyword) > 0,
    is_integer(Limit),
    Limit > 0,
    is_integer(Offset),
    Offset >= 0
->
    SinceParam =
        case SinceMs of
            unbounded -> null;
            Ms when is_integer(Ms) -> Ms
        end,
    Visible = msg_s2c_delete_repo:history_visible_sql(<<"m">>, <<"0">>),
    Body =
        <<"(CASE WHEN left(ltrim(m.payload),1)='{' THEN m.payload::jsonb ELSE '{}'::jsonb END)">>,
    Match =
        <<
            "(",
            Body/binary,
            "->>'text') ILIKE ('%' || $4 || '%')",
            " OR to_tsvector('jiebacfg', coalesce(",
            Body/binary,
            "->>'text', ",
            Body/binary,
            "->>'quote_text', ",
            Body/binary,
            "->>'content', '')) @@ websearch_to_tsquery('jiebacfg', $4)"
        >>,
    Where =
        <<
            "m.chat_type='c2c' AND m.conversation_kind='organization_direct'",
            " AND m.conversation_id=$1::bigint AND m.conv_key=$2",
            " AND m.e2ee IS NULL",
            " AND (m.expire_at IS NULL OR m.expire_at > NOW())",
            " AND ($3::bigint IS NULL OR m.accepted_at >= to_timestamp($3::double precision/1000.0))",
            " AND ",
            Visible/binary,
            " AND (",
            Match/binary,
            ")"
        >>,
    CountSql = <<"SELECT count(*) AS total FROM public.msg_store m WHERE ", Where/binary>>,
    PageSql =
        <<
            "SELECT m.msg_id, m.chat_type, m.conv_seq, m.msg_type, m.from_id, m.to_id,",
            " m.group_id, m.e2ee, m.sender_did, m.payload, m.created_at, m.server_ts,",
            " m.accepted_at, m.conversation_kind, m.conversation_id",
            " FROM public.msg_store m WHERE ",
            Where/binary,
            " ORDER BY m.conv_seq DESC LIMIT $5::int OFFSET $6::int"
        >>,
    BaseParams = [Conv, ConvKey, SinceParam, Keyword],
    case elib_pg:query(CountSql, BaseParams) of
        {ok, [#{<<"total">> := Total}]} when is_integer(Total), Total >= 0 ->
            case elib_pg:query(PageSql, BaseParams ++ [Limit, Offset]) of
                {ok, Rows} -> {ok, Rows, Total};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, search_unavailable}
    end;
search_page(_, _, _, _, _, _) ->
    {error, invalid_request}.

%% @doc Mark visible organization direct messages addressed to `Actor` as read.
%% Every message id must belong to this conversation and be visible since the
%% caller's visibility start. Read state is idempotent in msg_read.
-spec mark_read(
    pos_integer(),
    binary(),
    pos_integer(),
    pos_integer(),
    binary(),
    [binary()],
    integer() | unbounded,
    binary()
) -> {ok, [binary()]} | {error, invalid_read_target | term()}.
mark_read(Conv, ConvKey, Actor, Peer, Did, MsgIds, SinceMs, ReadAtRfc) when
    is_integer(Conv),
    Conv > 0,
    is_binary(ConvKey),
    is_integer(Actor),
    Actor > 0,
    is_integer(Peer),
    Peer > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    is_list(MsgIds),
    MsgIds =/= []
->
    SinceParam =
        case SinceMs of
            unbounded -> null;
            Ms when is_integer(Ms) -> Ms
        end,
    Unique = lists:usort(MsgIds),
    elib_pg:with_tx(fun(Conn) ->
        Sql =
            <<
                "SELECT m.msg_id, m.from_id FROM public.msg_store m",
                " WHERE m.chat_type='c2c' AND m.conversation_kind='organization_direct'",
                " AND m.conversation_id=$1::bigint AND m.conv_key=$2 AND m.to_id=$3",
                " AND m.msg_id = ANY($4::varchar[])",
                " AND ($5::bigint IS NULL OR m.accepted_at >= to_timestamp($5::double precision/1000.0))",
                " AND (m.expire_at IS NULL OR m.expire_at > NOW())",
                " AND NOT EXISTS (SELECT 1 FROM public.msg_s2c_delete_tombstone del",
                " WHERE del.conv_key=m.conv_key AND del.msg_id=m.msg_id",
                " AND del.conv_seq=m.conv_seq AND del.hidden_for_uid IN (0,$3))"
            >>,
        case elib_pg:query(Conn, Sql, [Conv, ConvKey, Actor, Unique, SinceParam]) of
            {ok, Rows} when length(Rows) =:= length(Unique) ->
                SamePeer =
                    lists:all(
                        fun(Row) -> maps:get(<<"from_id">>, Row, null) =:= Peer end,
                        Rows
                    ),
                case SamePeer of
                    true ->
                        case
                            msg_read_repo:save_read_batch_tx(
                                Conn, Unique, Peer, Actor, Did, ReadAtRfc
                            )
                        of
                            ok ->
                                {ok, Unique};
                            {error, _} = Error ->
                                Error
                        end;
                    false ->
                        {error, invalid_read_target}
                end;
            {ok, _} ->
                {error, invalid_read_target};
            {error, _} = Error ->
                Error
        end
    end);
mark_read(_, _, _, _, _, _, _, _) ->
    {error, invalid_read_target}.

%% @doc Organization-direct message revoke/delete: inserts the shared history
%% tombstone and removes the active msg_c2c row in the same transaction.
%% Only the sender's own domain row is eligible; personal rows are untouched.
-spec message_action(
    pos_integer(),
    binary(),
    pos_integer(),
    pos_integer(),
    binary(),
    revoke | delete,
    integer() | unbounded
) -> {ok, #{duplicate := boolean(), conv_seq := integer()}} | {error, term()}.
message_action(Conv, ConvKey, Actor, Peer, MsgId, Action, SinceMs) when
    is_integer(Conv),
    Conv > 0,
    is_binary(ConvKey),
    is_integer(Actor),
    Actor > 0,
    is_integer(Peer),
    Peer > 0,
    is_binary(MsgId),
    byte_size(MsgId) > 0,
    (Action =:= revoke orelse Action =:= delete)
->
    SinceParam =
        case SinceMs of
            unbounded -> null;
            Ms when is_integer(Ms) -> Ms
        end,
    elib_pg:with_tx(fun(Conn) ->
        message_action_tx(Conn, Conv, ConvKey, Actor, Peer, MsgId, Action, SinceParam)
    end);
message_action(_, _, _, _, _, _, _) ->
    {error, invalid_request}.

message_action_tx(Conn, Conv, ConvKey, Actor, Peer, MsgId, Action, SinceParam) ->
    case find_org_message_tx(Conn, Conv, ConvKey, MsgId, SinceParam) of
        {ok, #{<<"from_id">> := Actor, <<"to_id">> := Peer, <<"conv_seq">> := Seq}} when
            is_integer(Seq), Seq > 0
        ->
            case
                elib_pg:query(
                    Conn,
                    <<
                        "SELECT conv_seq FROM public.msg_s2c_delete_tombstone",
                        " WHERE conv_key=$1 AND msg_id=$2 AND hidden_for_uid=0 LIMIT 1"
                    >>,
                    [ConvKey, MsgId]
                )
            of
                {ok, [_]} ->
                    {ok, #{duplicate => true, conv_seq => Seq}};
                {ok, []} ->
                    insert_tombstone_tx(Conn, Conv, ConvKey, Actor, Peer, MsgId, Action, Seq);
                {error, _} = Error ->
                    Error
            end;
        {ok, #{<<"from_id">> := _Other}} ->
            {error, forbidden};
        {ok, _} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.

%% msg_store is the authoritative history source (it owns conv_key); msg_c2c
%% has no conv_key column and only mirrors the active formal row.
find_org_message_tx(Conn, Conv, ConvKey, MsgId, SinceParam) ->
    Sql =
        <<
            "SELECT m.msg_id, m.from_id, m.to_id, m.conv_seq FROM public.msg_store m",
            " WHERE m.chat_type='c2c' AND m.conversation_kind='organization_direct'",
            " AND m.conversation_id=$1::bigint AND m.conv_key=$2 AND m.msg_id=$3",
            " AND ($4::bigint IS NULL OR m.accepted_at >= to_timestamp($4::double precision/1000.0))",
            " AND (m.expire_at IS NULL OR m.expire_at > NOW()) LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [Conv, ConvKey, MsgId, SinceParam]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, _} = Error -> Error
    end.

%% Same shape as the personal C2C_DEL_EVERYONE formal delete
%% (msg_s2c_delete_repo:delete_formal), restricted to the organization
%% direct domain so a personal row with the same ids is never removed.
insert_tombstone_tx(Conn, Conv, ConvKey, Actor, Peer, MsgId, Action, Seq) ->
    DeleteSql =
        <<
            "DELETE FROM public.msg_c2c WHERE msg_id=$1 AND from_id=$2 AND to_id=$3 AND conv_seq=$4",
            " AND conversation_kind='organization_direct' AND conversation_id=$5::bigint"
        >>,
    case elib_pg:execute_count(Conn, DeleteSql, [MsgId, Actor, Peer, Seq, Conv]) of
        {ok, _} ->
            EventId = iolist_to_binary([
                <<"orgdm-">>,
                atom_to_binary(Action, utf8),
                <<"-">>,
                integer_to_binary(erlang:unique_integer([positive])),
                <<"-">>,
                MsgId
            ]),
            InsertSql =
                <<
                    "INSERT INTO public.msg_s2c_delete_tombstone",
                    " (conv_key,msg_id,conv_seq,hidden_for_uid,event_id)",
                    " VALUES ($1,$2,$3,0,$4)",
                    " ON CONFLICT (conv_key,msg_id,conv_seq,hidden_for_uid) DO NOTHING",
                    " RETURNING event_id"
                >>,
            case elib_pg:query(Conn, InsertSql, [ConvKey, MsgId, Seq, EventId]) of
                {ok, [_]} -> {ok, #{duplicate => false, conv_seq => Seq}};
                {ok, []} -> {ok, #{duplicate => true, conv_seq => Seq}};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc Newest first, keyset paged by conversation id. `Before` 0 starts the list.
%% Includes the caller's unread count per conversation (per-user read state).
-spec list_for(pos_integer(), pos_integer(), non_neg_integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
list_for(Org, User, Before, Limit) ->
    Sql =
        <<
            "SELECT c.id, c.organization_id, p.id AS peer_user_id,",
            " p.nickname AS peer_nickname, p.avatar AS peer_avatar,",
            " COALESCE((SELECT count(*) FROM (",
            " SELECT m.msg_id FROM public.msg_store m",
            " WHERE m.chat_type='c2c' AND m.conversation_kind='organization_direct'",
            " AND m.conversation_id=c.id AND m.to_id=$2",
            " AND (m.expire_at IS NULL OR m.expire_at > NOW())",
            " AND v.visible_since IS NOT NULL AND m.accepted_at >= v.visible_since",
            " AND NOT EXISTS (SELECT 1 FROM public.msg_read r",
            " WHERE r.msg_id=m.msg_id AND r.to_uid=$2)",
            " AND NOT EXISTS (SELECT 1 FROM public.msg_s2c_delete_tombstone del",
            " WHERE del.conv_key=m.conv_key AND del.msg_id=m.msg_id",
            " AND del.conv_seq=m.conv_seq AND del.hidden_for_uid IN (0,$2))",
            " UNION",
            %% msg_c2c mirrors only active formal rows (no conv_key); a revoke
            %% or delete removes the row in the same transaction as the tombstone.
            " SELECT m.msg_id FROM public.msg_c2c m",
            " WHERE m.conversation_kind='organization_direct'",
            " AND m.conversation_id=c.id AND m.to_id=$2",
            " AND (m.expire_at IS NULL OR m.expire_at > NOW())",
            " AND v.visible_since IS NOT NULL AND m.accepted_at >= v.visible_since",
            " AND NOT EXISTS (SELECT 1 FROM public.msg_read r",
            " WHERE r.msg_id=m.msg_id AND r.to_uid=$2)",
            " ) u),0)::bigint AS unread_count",
            " FROM public.organization_direct_conversation c",
            " JOIN public.\"user\" p ON p.id=CASE WHEN c.user_id_low=$2",
            " THEN c.user_id_high ELSE c.user_id_low END",
            " LEFT JOIN public.organization_direct_conversation_visibility v",
            " ON v.organization_id=c.organization_id AND v.user_id=$2",
            " WHERE c.organization_id=$1 AND $2 IN (c.user_id_low,c.user_id_high)",
            " AND ($3::bigint=0 OR c.id<$3::bigint) ORDER BY c.id DESC LIMIT $4::int"
        >>,
    elib_pg:query(Sql, [Org, User, Before, Limit]).
