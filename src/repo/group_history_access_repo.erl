-module(group_history_access_repo).
-moduledoc "Current group history generation authorized with fresh discussion entitlement.".
-export([authorize/2, authorize_strict/2, history_window_sql/0]).

%% @doc 既有 fail-closed 合同：查询失败折叠成 denied，供只需要「可见/不可见」
%% 二值结论的调用方使用。需要区分「无权访问」与「存储故障」的调用方必须改用
%% authorize_strict/2——折叠会让存储故障在下游被伪装成「无增量」空成功（SYNC-01）。
-spec authorize(integer(), integer()) -> {ok, map()} | {error, denied}.
authorize(Uid, Gid) ->
    case authorize_strict(Uid, Gid) of
        {error, {storage_unavailable, _}} ->
            {error, denied};
        Other ->
            Other
    end.

%% @doc 与 authorize/2 同一谓词，但查询失败返回 {error, {storage_unavailable, Reason}}
%% 而非折叠成 denied；0 行/多行仍为 denied（fail-closed）。
-spec authorize_strict(integer(), integer()) ->
    {ok, map()} | {error, denied} | {error, {storage_unavailable, term()}}.
authorize_strict(Uid, Gid) ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"grp.id">>, <<"$2">>),
    {Columns, Joins, Active} = history_window_sql(),
    Sql =
        <<"SELECT ", Columns/binary,
            ", COALESCE(mss.seq, history_window.start_seq - 1) AS end_seq ",
            "FROM public.group_member_generation gmg ",
            "JOIN public.group_member gm ON gm.group_id = gmg.group_id ",
            " AND gm.user_id = gmg.user_id AND gm.status = 1 ",
            "JOIN public.\"group\" grp ON grp.id = gmg.group_id AND grp.status = 1 ", Joins/binary,
            "LEFT JOIN public.msg_store_seq mss ON mss.conv_key = 'c2g:' || gmg.group_id::text ",
            " AND mss.seq >= history_window.start_seq ",
            "WHERE gmg.group_id = $1 AND gmg.user_id = $2 AND gmg.end_seq IS NULL AND ",
            Entitlement/binary, " AND ", Active/binary>>,
    case elib_pg:query(Sql, [Gid, Uid]) of
        {ok, [
            #{
                <<"generation_no">> := GenNo,
                <<"start_seq">> := StartSeq,
                <<"end_seq">> := EndSeq,
                <<"journal_epoch">> := Epoch,
                <<"journal_member_version">> := Version
            }
        ]} ->
            case msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) of
                ok -> {ok, #{generation_no => GenNo, start_seq => StartSeq, end_seq => EndSeq}};
                {error, _} = Error -> Error
            end;
        {ok, _} ->
            %% 0 行或多行（多行被部分唯一索引排除，防御性 deny）→ fail-closed
            {error, denied};
        {error, Reason} ->
            {error, {storage_unavailable, Reason}}
    end.

%% Cutover uses WAL seq 1 for PG high-water + 1. A rejoin position
%% is the last WAL seq of the previous tenure, so the new floor is exclusive.
-spec history_window_sql() -> {binary(), binary(), binary()}.
history_window_sql() ->
    Columns =
        <<"gmg.generation_no + history_window.member_version - 1 AS generation_no, ",
            "history_window.start_seq, COALESCE(cutover.cutover_epoch,0) AS journal_epoch, ",
            "history_window.member_version AS journal_member_version">>,
    Joins =
        <<"LEFT JOIN public.msg_journal_c2g_cutover cutover ON cutover.group_id=gmg.group_id ",
            "LEFT JOIN LATERAL (SELECT rejoin.member_version,rejoin.journal_position ",
            "FROM public.msg_journal_c2g_member_rejoin rejoin WHERE rejoin.group_id=gmg.group_id ",
            "AND rejoin.user_id=gmg.user_id AND rejoin.cutover_epoch=cutover.cutover_epoch ",
            "ORDER BY rejoin.member_version DESC LIMIT 1) latest_rejoin ON true ",
            "CROSS JOIN LATERAL (SELECT COALESCE(latest_rejoin.member_version,1) AS member_version, ",
            "GREATEST(gmg.start_seq,cutover.pg_high_water_seq + latest_rejoin.journal_position + 1) AS start_seq) ",
            "history_window ">>,
    Active = msg_journal_c2g_cutover_repo:current_member_sql(<<"gmg.group_id">>, <<"gmg.user_id">>),
    {Columns, Joins, Active}.
