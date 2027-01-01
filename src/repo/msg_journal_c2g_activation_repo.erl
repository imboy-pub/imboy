-module(msg_journal_c2g_activation_repo).
-moduledoc "Durable activation intent and restricted PG fence preparation for ordinary groups.".

-export([enqueue_tx/3, scope/2, prepare/2, pending_page/3, complete/2]).

-spec enqueue_tx(pid(), pos_integer(), binary()) -> ok.
enqueue_tx(Conn, Group, Tenant) ->
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_activation_intent(group_id,tenant) ",
            "SELECT g.id,$2 FROM public.\"group\" g WHERE g.id=$1 AND g.status=1 ",
            "AND g.scope IN ('personal','workspace') AND g.e2ee_mode=0 ",
            "AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id) ",
            "AND NOT EXISTS (SELECT 1 FROM public.msg_journal_c2g_cutover c WHERE c.group_id=g.id) ",
            "ON CONFLICT (group_id) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [Group, Tenant]) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {group_activation_enqueue_failed, Reason}})
    end.

%% Scope is server-derived; a conflicting tenant cannot prepare or claim readiness.
-spec scope(pos_integer(), binary()) -> {ok, personal | workspace} | {error, term()}.
scope(Group, Tenant) ->
    Sql =
        <<"SELECT g.scope,i.tenant FROM public.\"group\" g ",
            "LEFT JOIN public.msg_journal_c2g_activation_intent i ON i.group_id=g.id ",
            "WHERE g.id=$1 AND g.status=1 AND g.scope IN ('personal','workspace') ",
            "AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id)">>,
    case elib_pg:query(Sql, [Group]) of
        {ok, [#{<<"tenant">> := Owner}]} when Owner =/= null, Owner =/= Tenant ->
            {error, group_activation_tenant_conflict};
        {ok, [#{<<"scope">> := <<"personal">>}]} ->
            {ok, personal};
        {ok, [#{<<"scope">> := <<"workspace">>}]} ->
            {ok, workspace};
        {ok, []} ->
            {error, group_activation_not_pending};
        {ok, _} ->
            {error, group_activation_scope_unavailable};
        {error, _} = Error ->
            Error
    end.

-spec prepare(pos_integer(), binary()) -> {ok, pos_integer()} | {error, term()}.
prepare(Group, Tenant) ->
    case
        elib_pg:with_tx(
            fun(Conn) ->
                ok = micro_community_access_repo:lock_group_tx(Conn, Group),
                Sql = <<"SELECT public.fn_msg_journal_c2g_prepare_activation($1,$2) AS epoch">>,
                case elib_pg:query(Conn, Sql, [Group, Tenant]) of
                    {ok, [#{<<"epoch">> := Epoch}]} when is_integer(Epoch), Epoch > 0 ->
                        {ok, Epoch};
                    {ok, [#{<<"epoch">> := null}]} ->
                        {error, group_activation_not_pending};
                    {error, Reason} ->
                        elib_pg:abort({rollback, Reason});
                    _ ->
                        {error, group_activation_prepare_failed}
                end
            end,
            [{reraise, false}]
        )
    of
        {ok, Epoch} -> {ok, Epoch};
        {error, _} = Error -> Error;
        {rollback, Reason} -> {error, Reason};
        _ -> {error, group_activation_prepare_failed}
    end.

-spec pending_page(binary(), non_neg_integer(), pos_integer()) ->
    {ok, [pos_integer()]} | {error, term()}.
pending_page(Tenant, After, Limit) ->
    Sql =
        <<"SELECT group_id FROM public.msg_journal_c2g_activation_intent ",
            "WHERE tenant=$1 AND group_id>$2 ORDER BY group_id LIMIT $3">>,
    case elib_pg:query(Sql, [Tenant, After, Limit]) of
        {ok, Rows} -> {ok, [Group || #{<<"group_id">> := Group} <- Rows]};
        {error, _} = Error -> Error
    end.

-spec complete(pos_integer(), binary()) -> ok | {error, term()}.
complete(Group, Tenant) ->
    case
        elib_pg:execute(
            <<"DELETE FROM public.msg_journal_c2g_activation_intent ",
                "WHERE group_id=$1 AND tenant=$2">>,
            [Group, Tenant]
        )
    of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.
