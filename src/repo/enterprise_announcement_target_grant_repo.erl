-module(enterprise_announcement_target_grant_repo).

-moduledoc "集成系统公告目标白名单持久化。".

-export([list_tx/3, replace_tx/4, allowed_tx/5]).

-type target() :: {group | channel | organization, pos_integer()}.

-spec list_tx(any(), pos_integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
list_tx(Conn, System, Org) ->
    Sql = <<
        "SELECT target_type AS type,target_id AS id FROM public.enterprise_announcement_target_grant"
        " WHERE system_id=$1 AND organization_id=$2 ORDER BY target_type,target_id"
    >>,
    elib_pg:query(Conn, Sql, [System, Org]).

%% Caller holds the system configuration lock, validates all targets, and
%% publishes the replacement, configuration version, and audit in one transaction.
-spec replace_tx(any(), pos_integer(), pos_integer(), [target()]) -> ok | {error, term()}.
replace_tx(Conn, System, Org, Targets) ->
    Delete = <<
        "DELETE FROM public.enterprise_announcement_target_grant WHERE system_id=$1 AND organization_id=$2"
    >>,
    case elib_pg:query(Conn, Delete, [System, Org]) of
        {ok, _} -> insert(Conn, System, Org, Targets);
        {error, _} = Error -> Error
    end.

insert(_, _, _, []) ->
    ok;
insert(Conn, System, Org, Targets) ->
    {Kinds, Ids} = lists:unzip([{atom_to_binary(Type), Id} || {Type, Id} <- Targets]),
    Sql = <<
        "INSERT INTO public.enterprise_announcement_target_grant(system_id,organization_id,target_type,target_id)"
        " SELECT $1,$2,typed.kind,typed.id FROM unnest($3::text[], $4::bigint[]) AS typed(kind,id)"
    >>,
    case elib_pg:query(Conn, Sql, [System, Org, Kinds, Ids]) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.

%% Sender authentication, binding and target state checks belong to the same
%% transaction. Missing or empty authorization rows never grant delivery.
-spec allowed_tx(any(), pos_integer(), pos_integer(), atom(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
allowed_tx(Conn, System, Org, Type, Id) ->
    Sql = <<
        "SELECT target_id FROM public.enterprise_announcement_target_grant"
        " WHERE system_id=$1 AND organization_id=$2 AND target_type=$3 AND target_id=$4 FOR SHARE"
    >>,
    case elib_pg:query(Conn, Sql, [System, Org, atom_to_binary(Type), Id]) of
        {ok, [_]} -> {ok, true};
        {ok, []} -> {ok, false};
        {error, _} = Error -> Error
    end.
