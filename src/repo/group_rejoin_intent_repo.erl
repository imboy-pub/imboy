-module(group_rejoin_intent_repo).
-moduledoc "Persist an already-authorized rejoin intent across ambiguous Journal responses.".

-export([stage_tx/4, fetch/2, matches_request_tx/4, advance_position_tx/4]).
-export_type([generation_key/0]).

-type generation_key() :: {pos_integer(), pos_integer(), pos_integer(), pos_integer()}.

%% The caller holds the group lock and has verified the chosen admission path.
%% Never replace a stored position when a previous Journal result is unknown.
-spec stage_tx(pid(), generation_key(), {pos_integer(), non_neg_integer(), binary()}, {
    pos_integer(), non_neg_integer()
}) ->
    {ok, non_neg_integer()} | {error, term()}.
stage_tx(
    Conn,
    {Group, Epoch, Uid, Version} = Key,
    {Authorizer, AuthVersion, RequestId},
    {Capacity, Position}
) ->
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_member_rejoin_intent ",
            "(group_id,cutover_epoch,user_id,revoked_version,authorized_by,authorizer_version,request_id,max_members,journal_position) ",
            "SELECT group_id,cutover_epoch,$3,$4,$5,$6,$7,$8,$9 FROM public.msg_journal_c2g_cutover ",
            "WHERE group_id=$1 AND cutover_epoch=$2 ", "ON CONFLICT DO NOTHING">>,
    case
        elib_pg:execute(Conn, Sql, [
            Group, Epoch, Uid, Version, Authorizer, AuthVersion, RequestId, Capacity, Position
        ])
    of
        {ok, 1} -> {ok, Position};
        {ok, 0} -> read_matching_intent(Conn, Key, {Authorizer, AuthVersion, RequestId}, Capacity);
        {error, _} = Error -> Error
    end.

read_matching_intent(
    Conn, {Group, Epoch, Uid, Version}, {Authorizer, AuthVersion, RequestId}, Capacity
) ->
    Sql =
        <<"SELECT authorized_by,authorizer_version,request_id,max_members,journal_position ",
            "FROM public.msg_journal_c2g_member_rejoin_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND revoked_version=$4">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Uid, Version]) of
        {ok, [
            #{
                <<"authorized_by">> := Authorizer,
                <<"authorizer_version">> := AuthVersion,
                <<"request_id">> := RequestId,
                <<"max_members">> := Capacity,
                <<"journal_position">> := Position
            }
        ]} ->
            {ok, Position};
        {ok, []} ->
            {error, group_rejoin_fence_changed};
        {ok, _} ->
            {error, group_rejoin_intent_conflict};
        {error, _} = Error ->
            Error
    end.

-spec fetch(generation_key(), pos_integer()) ->
    {ok, pos_integer(), non_neg_integer(), term()} | {error, term()}.
fetch({Group, Epoch, Uid, Version}, Authorizer) ->
    Sql =
        <<"SELECT max_members,journal_position,authorizer_version FROM public.msg_journal_c2g_member_rejoin_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND revoked_version=$4 ",
            "AND authorized_by=$5">>,
    case elib_pg:query(Sql, [Group, Epoch, Uid, Version, Authorizer]) of
        {ok, [
            #{
                <<"max_members">> := Max,
                <<"journal_position">> := Position,
                <<"authorizer_version">> := AuthVersion
            }
        ]} ->
            {ok, Max, Position, authority(Authorizer, AuthVersion)};
        {ok, _} ->
            {error, group_rejoin_intent_missing};
        {error, _} = Error ->
            Error
    end.

-spec matches_request_tx(pid(), generation_key(), pos_integer(), binary()) -> ok | {error, term()}.
matches_request_tx(Conn, {Group, Epoch, Uid, Version}, Authorizer, RequestId) ->
    Sql =
        <<"SELECT 1 AS exact FROM public.msg_journal_c2g_member_rejoin_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND revoked_version=$4 ",
            "AND authorized_by=$5 AND request_id=$6">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Uid, Version, Authorizer, RequestId]) of
        {ok, [#{<<"exact">> := 1}]} -> ok;
        {ok, _} -> {error, group_rejoin_intent_conflict};
        {error, _} = Error -> Error
    end.

authority(_, 0) -> public_self_join;
authority(Authorizer, Version) -> {inviter, Authorizer, Version}.

%% Only after a definitive Ra position rejection. A timeout alone is not
%% permission to move the intent or change its event fingerprint.
-spec advance_position_tx(pid(), generation_key(), non_neg_integer(), non_neg_integer()) ->
    ok | {error, term()}.
advance_position_tx(Conn, {Group, Epoch, Uid, Version}, Old, New) when
    is_integer(Old), Old >= 0, is_integer(New), New > Old
->
    Sql =
        <<"UPDATE public.msg_journal_c2g_member_rejoin_intent SET journal_position=$6 ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND revoked_version=$4 ",
            "AND journal_position=$5">>,
    case elib_pg:execute(Conn, Sql, [Group, Epoch, Uid, Version, Old, New]) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, group_rejoin_intent_changed};
        {error, _} = Error -> Error
    end;
advance_position_tx(_, _, _, _) ->
    {error, invalid_group_rejoin_position}.
