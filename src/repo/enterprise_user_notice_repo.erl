%%% @doc 企业通知存储（SEC-10b / SEC-13）：per-user、追加写、登录投递后置 seen。
-module(enterprise_user_notice_repo).

-export([insert_tx/7, take_unseen_tx/3]).

-spec insert_tx(any(), integer(), integer() | null, binary(), binary(), binary(), map()) ->
    ok | {error, term()}.
insert_tx(Conn, UserId, OrgId, Kind, Title, Body, Detail) ->
    Sql = <<
        "INSERT INTO enterprise_user_notice"
        " (user_id, organization_id, kind, title, body, detail)"
        " VALUES ($1, $2, $3, $4, $5, $6)"
    >>,
    case elib_pg:execute(Conn, Sql, [UserId, OrgId, Kind, Title, Body, jsone:encode(Detail)]) of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 取未读通知并置 seen（登录后独立短事务；调用方失败忽略）。
-spec take_unseen_tx(any(), integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
take_unseen_tx(Conn, UserId, Limit) ->
    Sql = <<
        "SELECT id, organization_id, kind, title, body"
        " FROM enterprise_user_notice"
        " WHERE user_id=$1 AND seen_at IS NULL"
        " ORDER BY id LIMIT $2 FOR UPDATE SKIP LOCKED"
    >>,
    case elib_pg:query(Conn, Sql, [UserId, Limit]) of
        {ok, Rows} ->
            Ids = [maps:get(<<"id">>, Row) || Row <- Rows],
            ok = mark_seen(Conn, Ids),
            {ok, [view(Row) || Row <- Rows]};
        {error, Reason} ->
            {error, Reason}
    end.

mark_seen(_Conn, []) ->
    ok;
mark_seen(Conn, Ids) ->
    lists:foreach(
        fun(Id) ->
            {ok, _} = elib_pg:execute(
                Conn,
                <<"UPDATE enterprise_user_notice SET seen_at=clock_timestamp() WHERE id=$1 AND seen_at IS NULL">>,
                [Id]
            )
        end,
        Ids
    ),
    ok.

view(Row) ->
    #{
        <<"id">> => maps:get(<<"id">>, Row),
        <<"organization_id">> => maps:get(<<"organization_id">>, Row),
        <<"kind">> => maps:get(<<"kind">>, Row),
        <<"title">> => maps:get(<<"title">>, Row),
        <<"body">> => maps:get(<<"body">>, Row)
    }.
