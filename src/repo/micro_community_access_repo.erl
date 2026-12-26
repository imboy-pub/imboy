-module(micro_community_access_repo).
-moduledoc "Additional discussion entitlement; existing group ACLs remain required.".
-export([
    predicate_sql/2, predicate_sql/3,
    discussion_deadline_sql/3,
    manager_eligible_tx/3,
    eligible/2,
    eligible_tx/3,
    filter_uids/2,
    lock_group_tx/2,
    lock_channel_tx/2,
    delivery_allowed/2,
    delivery_allowed_strict/2,
    deactivate_tx/3
]).

%% Expressions are fixed source SQL identifiers or placeholders, never request input.
predicate_sql(GroupExpr, UidExpr) ->
    Enabled =
        try
            imboy_policy:current_profile() =/= phase1_delivery andalso
                imboy_feature:enabled(channel)
        catch
            _:_ -> false
        end,
    predicate_sql(GroupExpr, UidExpr, Enabled).

predicate_sql(GroupExpr, UidExpr, Enabled) ->
    Parent = organization_resource_access_repo:group_predicate_sql(GroupExpr, UidExpr),
    Discussion = discussion_predicate_sql(GroupExpr, UidExpr, Enabled),
    <<"(", Parent/binary, " AND (", Discussion/binary, "))">>.

discussion_predicate_sql(GroupExpr, _UidExpr, false) ->
    <<"NOT EXISTS (SELECT 1 FROM public.channel mc WHERE mc.discussion_group_id = ",
        GroupExpr/binary, ")">>;
discussion_predicate_sql(GroupExpr, UidExpr, true) ->
    Manager = manager_sql(UidExpr),
    <<"(NOT EXISTS (SELECT 1 FROM public.channel mc WHERE mc.discussion_group_id = ",
        GroupExpr/binary, ") OR EXISTS (SELECT 1 FROM public.channel mc ",
        "JOIN public.\"group\" mg ON mg.id = mc.discussion_group_id ",
        "WHERE mc.discussion_group_id = ", GroupExpr/binary,
        " AND mc.status = 1 AND mc.scope = 'personal' AND mg.scope = 'personal'",
        " AND mg.owner_uid = mc.creator_uid AND mg.status = 1 AND mg.type = 2 AND mg.join_limit = 3 AND mg.e2ee_mode "
        "= 0", " AND (", Manager/binary,
        " OR (EXISTS (SELECT 1 FROM public.channel_subscription ms ",
        "WHERE ms.channel_id = mc.id AND ms.user_id = ", UidExpr/binary,
        " AND ms.status = 1) AND (mc.access_type <> 1 OR EXISTS (",
        "SELECT 1 FROM public.channel_order mo WHERE mo.channel_id = mc.id ", "AND mo.user_id = ",
        UidExpr/binary, " AND mo.status = 1 ",
        "AND (mo.subscription_end_at IS NULL OR mo.subscription_end_at > clock_timestamp())))))))">>.

manager_sql(UidExpr) ->
    <<"(COALESCE(NULLIF((SELECT ma.role FROM public.channel_admin ma ",
        "WHERE ma.channel_id = mc.id AND ma.user_id = ", UidExpr/binary,
        " LIMIT 1), 0), CASE WHEN mc.creator_uid = ", UidExpr/binary,
        " THEN 3 ELSE 0 END) >= 2 AND (mg.owner_uid = ", UidExpr/binary,
        " OR EXISTS (SELECT 1 FROM public.group_member mm WHERE mm.group_id = mg.id ",
        "AND mm.user_id = ", UidExpr/binary, " AND mm.status = 1 AND mm.role >= 3)))">>.

manager_eligible_tx(Conn, Channel, Uid) ->
    Manager = manager_sql(<<"$2">>),
    Sql =
        <<"SELECT ", Manager/binary, " AS allowed FROM public.channel mc ",
            "JOIN public.\"group\" mg ON mg.id=mc.discussion_group_id WHERE mc.id=$1">>,
    case elib_pg:query(Conn, Sql, [Channel, Uid]) of
        {ok, [#{<<"allowed">> := Allowed}]} -> {ok, Allowed};
        {ok, []} -> {ok, false};
        {error, _} = Error -> Error
    end.

%% Expressions come from the snapshot query, never request input. A valid
%% open or manager entitlement receives the normal deadline. A paid reader's
%% latest still-active order can only shorten that deadline.
discussion_deadline_sql(GroupExpr, UidExpr, DeadlineExpr) ->
    Eligible = predicate_sql(GroupExpr, UidExpr, true),
    Manager = manager_sql(UidExpr),
    <<"(SELECT CASE WHEN ", Manager/binary, " OR mc.access_type<>1 THEN ", DeadlineExpr/binary,
        " ELSE (SELECT max(CASE WHEN mo.subscription_end_at IS NULL THEN ", DeadlineExpr/binary,
        " ELSE least(", DeadlineExpr/binary,
        ",floor(extract(epoch FROM mo.subscription_end_at)*1000)::bigint) END) ",
        "FROM public.channel_order mo WHERE mo.channel_id=mc.id AND mo.user_id=", UidExpr/binary,
        " AND mo.status=1 AND (mo.subscription_end_at IS NULL OR mo.subscription_end_at>clock_timestamp())) END ",
        "FROM public.channel mc JOIN public.\"group\" mg ON mg.id=mc.discussion_group_id ",
        "WHERE mc.discussion_group_id=", GroupExpr/binary, " AND ", Eligible/binary, ")">>.

eligible(Gid, Uid) when is_integer(Gid), Gid > 0, is_integer(Uid), Uid > 0 ->
    Sql = query_sql(),
    case elib_pg:one(Sql, [Gid, Uid]) of
        {ok, #{<<"allowed">> := true}} -> true;
        _ -> false
    end;
eligible(_, _) ->
    false.

eligible_tx(Conn, Gid, Uid) ->
    ok = lock_group_tx(Conn, Gid),
    case elib_pg:query(Conn, query_sql(), [Gid, Uid]) of
        {ok, [#{<<"allowed">> := true}]} -> true;
        _ -> false
    end.

%% The management binding writer uses a conflicting table lock. Take this before
%% looking up a nullable binding so a concurrent bind cannot become a phantom.
lock_group_tx(Conn, Gid) ->
    _ = checked(Conn, <<"LOCK TABLE public.channel IN ROW EXCLUSIVE MODE">>, []),
    Binding =
        checked(
            Conn, <<"SELECT id FROM public.channel WHERE discussion_group_id=$1 FOR UPDATE">>, [
                Gid
            ]
        ),
    %% Membership writes, invitation checks and message staging must all take
    %% the group lock before member/sequence locks, including unbound groups.
    _ = checked(Conn, <<"SELECT id FROM public.\"group\" WHERE id=$1 FOR UPDATE">>, [Gid]),
    case Binding of
        [] ->
            ok;
        [_] ->
            lock_sequence(Conn, Gid)
    end.

lock_channel_tx(Conn, Cid) ->
    _ = checked(Conn, <<"LOCK TABLE public.channel IN ROW EXCLUSIVE MODE">>, []),
    case
        checked(Conn, <<"SELECT discussion_group_id FROM public.channel WHERE id=$1 FOR UPDATE">>, [
            Cid
        ])
    of
        [#{<<"discussion_group_id">> := Gid}] when is_integer(Gid) ->
            ok = lock_group_tx(Conn, Gid),
            Gid;
        _ ->
            null
    end.

lock_sequence(Conn, Gid) ->
    _ = checked(
        Conn,
        <<
            "INSERT INTO public.msg_store_seq(conv_key,seq) "
            "VALUES('c2g:'||$1::bigint::text,0) ON CONFLICT(conv_key) "
            "DO UPDATE SET seq=public.msg_store_seq.seq RETURNING seq"
        >>,
        [Gid]
    ),
    ok.

checked(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> throw({abort_tx, {discussion_access_query_failed, Reason}})
    end.

%% Delivery needs current membership in addition to channel entitlement. Unbound
%% traffic retains its group rules, with live parent eligibility for workspace resources.
delivery_allowed(Gid, Uid) ->
    case elib_pg:one(delivery_sql(), [Gid, Uid]) of
        {ok, #{<<"allowed">> := true}} -> true;
        _ -> false
    end.

%% @doc 与 delivery_allowed/2 同谓词，但查询失败/行形态异常返回 {error, Reason}
%% 而非折叠成 false——供投递侧区分「无权投递」与「存储故障」使用：折叠会把
%% 存储抖动伪装成拒绝，投递侧据此做按设备 ACK 等不可逆动作时会永久丢单设备
%% 投递（SYNC-01 同类教训，见 msg_s2c_ds read_msg_split）。
-spec delivery_allowed_strict(integer(), integer()) -> {ok, boolean()} | {error, term()}.
delivery_allowed_strict(Gid, Uid) ->
    case elib_pg:one(delivery_sql(), [Gid, Uid]) of
        {ok, #{<<"allowed">> := Allowed}} when is_boolean(Allowed) -> {ok, Allowed};
        {ok, Other} -> {error, {unexpected_delivery_predicate_row, Other}};
        {error, Reason} -> {error, Reason}
    end.

delivery_sql() ->
    Predicate = predicate_sql(<<"$1">>, <<"$2">>),
    Parent = organization_resource_access_repo:group_predicate_sql(<<"$1">>, <<"$2">>),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"$1">>, <<"$2">>),
    <<
        "SELECT (",
        Parent/binary,
        " AND ",
        Active/binary,
        " AND EXISTS (SELECT 1 FROM public.\"group\" dg WHERE dg.id=$1 AND dg.status=1)",
        " AND (NOT EXISTS(SELECT 1 FROM public.channel WHERE discussion_group_id=$1) "
        "OR ((",
        Predicate/binary,
        ") AND EXISTS(SELECT 1 FROM public.group_member gm "
        "JOIN public.\"group\" g ON g.id=gm.group_id WHERE gm.group_id=$1 "
        "AND gm.user_id=$2 AND gm.status=1 AND g.status=1)))) AS allowed"
    >>.

deactivate_tx(Conn, Gid, Uid) ->
    _ = checked(
        Conn,
        <<"UPDATE public.group_member SET status=0 WHERE group_id=$1 AND user_id=$2 AND status=1 RETURNING id">>,
        [Gid, Uid]
    ),
    _ = checked(
        Conn,
        <<
            "UPDATE public.\"group\" SET member_count=(SELECT count(*) FROM public.group_member "
            "WHERE group_id=$1 AND status=1) WHERE id=$1 RETURNING id"
        >>,
        [Gid]
    ),
    ok.

query_sql() ->
    %% Both parameters remain typed and bound even when the disabled predicate
    %% intentionally ignores uid. epgsql rejects surplus bind parameters.
    Predicate = predicate_sql(<<"request.gid">>, <<"request.uid">>),
    <<"SELECT (", Predicate/binary,
        ") AS allowed FROM "
        "(SELECT $1::bigint AS gid, $2::bigint AS uid) request">>.

filter_uids(Gid, Uids) ->
    Predicate = predicate_sql(<<"$1">>, <<"mu.uid">>),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"$1">>, <<"mu.uid">>),
    Sql =
        <<"SELECT mu.uid FROM unnest($2::bigint[]) AS mu(uid) WHERE ", Predicate/binary, " AND ",
            Active/binary>>,
    case elib_pg:query(Sql, [Gid, Uids]) of
        {ok, Rows} -> {ok, [Uid || #{<<"uid">> := Uid} <- Rows]};
        {error, _} = Error -> Error
    end.
