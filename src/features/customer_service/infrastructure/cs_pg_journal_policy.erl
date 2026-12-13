-module(cs_pg_journal_policy).
-moduledoc "Keep the canonical workspace retention version fenced with Journal admission.".

-include("generated/imboy_product_features.hrl").

-export([guard_workspace_tx/3, verified_tx/3, precondition/2, with_policy_insert/6]).

-define(DATA_CLASS, <<"enterprise_message">>).
-define(MAX_ID, 16#7fffffffffffffff).
-define(MAX_SMALL, 16#7fffffff).
-define(ID(N), (is_integer(N) andalso N > 0 andalso N =< ?MAX_ID)).
-define(POS32(N), (is_integer(N) andalso N > 0 andalso N =< ?MAX_SMALL)).

-define(COLUMN, <<
    "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute"
    " WHERE attrelid='public.workspace'::regclass AND attname='journal_cs_policy_guarded'"
    " AND attnum>0 AND NOT attisdropped) AS installed"
>>).
-define(OWNERSHIP, <<
    "SELECT journal_cs_policy_guarded FROM public.workspace WHERE organization_id=$1 AND id=$2 FOR UPDATE"
>>).

-type fence() :: {binary(), pos_integer(), binary()}.

%% Enrollment and policy appends take this workspace advisory before row locks.
-spec guard_workspace_tx(pid(), pos_integer(), pos_integer()) -> ok | {error, term()}.
guard_workspace_tx(Conn, Org, Workspace) ->
    case journal_revision_repo:lock_tx(Conn, key(Org, Workspace)) of
        ok ->
            Sql = <<
                "UPDATE public.workspace SET journal_cs_policy_guarded=true"
                " WHERE organization_id=$1 AND id=$2 RETURNING id"
            >>,
            case elib_pg:query(Conn, Sql, [Org, Workspace]) of
                {ok, [#{<<"id">> := Workspace}]} -> ok;
                {ok, _} -> {error, cs_policy_workspace_missing};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

-spec verified_tx(pid(), pos_integer(), pos_integer()) -> {ok, fence(), map()} | {error, term()}.
verified_tx(Conn, Org, Workspace) ->
    Key = key(Org, Workspace),
    case journal_revision_guard:verified_revision_tx(Conn, Key, snapshot(Org, Workspace)) of
        {ok, Revision, Value} -> decode(Key, Revision, Value);
        {error, _} = Error -> Error
    end.

-spec precondition(pos_integer(), pos_integer()) -> {ok, fence(), map()} | {error, term()}.
precondition(Org, Workspace) ->
    Key = key(Org, Workspace),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, Revision, Value}}} -> decode(Key, Revision, Value);
        {ok, _} -> {error, cs_retention_policy_unavailable};
        {error, _} = Error -> Error
    end.

-spec with_policy_insert(pos_integer(), pos_integer(), term(), term(), term(), fun((pid()) -> T)) ->
    T | {error, term()}.
with_policy_insert(Org, Workspace, Id, Version, Days, Insert) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        Key = key(Org, Workspace),
        case journal_revision_repo:lock_tx(Conn, Key) of
            ok -> insert_by_workspace(Conn, {Org, Workspace, Id, Version, Days}, Key, Insert);
            {error, _} = Error -> Error
        end
    end),
    finish(Org, Workspace, Result).

insert_by_workspace(Conn, {Org, Workspace, _, _, _} = Policy, Key, Insert) ->
    case guarded(Conn, Org, Workspace) of
        {ok, false} -> Insert(Conn);
        {ok, true} -> insert_guarded(Conn, Policy, Key, Insert);
        {error, _} = Error -> Error
    end.

guarded(Conn, Org, Workspace) ->
    case elib_pg:query(Conn, ?COLUMN, []) of
        {ok, [#{<<"installed">> := false}]} ->
            {ok, false};
        {ok, [#{<<"installed">> := true}]} ->
            case elib_pg:query(Conn, ?OWNERSHIP, [Org, Workspace]) of
                {ok, [#{<<"journal_cs_policy_guarded">> := Guarded}]} when is_boolean(Guarded) ->
                    {ok, Guarded};
                {ok, []} ->
                    {ok, false};
                {ok, _} ->
                    {error, cs_retention_policy_unavailable};
                {error, _} = Error ->
                    Error
            end;
        {ok, _} ->
            {error, cs_retention_policy_unavailable};
        {error, _} = Error ->
            Error
    end.

insert_guarded(Conn, {Org, Workspace, Id, Version, Days}, Key, Insert) when
    ?ID(Id), ?POS32(Version), ?POS32(Days)
->
    try
        _ = journal_revision_guard:prepare_tx(Conn, Key, snapshot(Org, Workspace)),
        Value = iolist_to_binary(
            lists:join($:, lists:map(fun integer_to_binary/1, [Org, Workspace, Id, Version, Days]))
        ),
        Sql = <<"SELECT set_config('imboy.cs_journal_policy_prepared',$1,true)">>,
        case elib_pg:query(Conn, Sql, [Value]) of
            {ok, [_]} ->
                case Insert(Conn) of
                    {error, _} = Error -> throw({rollback, {cs_policy_change, Error}});
                    Result -> Result
                end;
            {error, Reason} ->
                throw({rollback, {cs_policy_change, {error, Reason}}});
            _ ->
                throw({rollback, {cs_policy_change, {error, cs_retention_policy_unavailable}}})
        end
    catch
        throw:{abort_tx, Cause} -> throw({rollback, {cs_policy_change, {error, Cause}}})
    end;
insert_guarded(_, _, _, _) ->
    {error, invalid_cs_retention_policy}.

finish(Org, Workspace, {rollback, {cs_policy_change, Result}}) ->
    _ = journal_revision_guard:reconcile(key(Org, Workspace), snapshot(Org, Workspace)),
    Result;
finish(_, _, {rollback, Cause}) ->
    {error, Cause};
finish(_, _, Result) ->
    Result.

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
snapshot(Org, Workspace) ->
    fun(Conn) ->
        case
            enterprise_business_facade:latest_policy_in(Org, #{
                connection => Conn, workspace_id => Workspace, data_class => ?DATA_CLASS
            })
        of
            {ok, #{id := Id, version := Version, retention_days := Days}} when
                ?ID(Id), ?POS32(Version), ?POS32(Days)
            ->
                {ok, <<1, Id:64, Version:32, Days:32>>};
            {error, not_found} ->
                {ok, <<1, 0>>};
            {error, _} = Error ->
                Error;
            _ ->
                {error, invalid_cs_retention_policy}
        end
    end.
-else.
snapshot(_, _) ->
    fun(_) -> {error, cs_retention_policy_unavailable} end.
-endif.

decode(Key, Revision, <<1, Id:64, Version:32, Days:32>> = Value) when
    ?ID(Revision), ?ID(Id), ?POS32(Version), ?POS32(Days)
->
    {ok, {Key, Revision, Value}, #{
        policy_id => Id, policy_version => Version, retention_days => Days
    }};
decode(_, _, _) ->
    {error, cs_retention_policy_unavailable}.

key(Org, Workspace) when ?ID(Org), ?ID(Workspace) ->
    <<"cs-retention:", (integer_to_binary(Org))/binary, $:, (integer_to_binary(Workspace))/binary>>.
