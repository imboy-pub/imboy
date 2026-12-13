-module(cs_pg_journal_seat_authority).
-moduledoc "Fence the currently enabled human assignment of a Journal-owned customer-service seat.".

-export([prepare_tx/3, lock_tx/3, verified_tx/4, precondition/3]).

-define(OWNERSHIP_COLUMN, <<
    "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_attribute"
    " WHERE attrelid='public.organization_business_identity'::regclass"
    " AND attname='journal_cs_seat_owned' AND attnum>0 AND NOT attisdropped) AS installed"
>>).
-define(OWNERSHIP, <<
    "SELECT journal_cs_seat_owned FROM public.organization_business_identity"
    " WHERE organization_id=$1 AND id=$2"
>>).
-define(SNAPSHOT, <<
    "SELECT a.user_id AS actor FROM public.organization_business_identity i"
    " JOIN public.customer_service_seat s ON s.organization_id=i.organization_id"
    " AND s.business_identity_id=i.id AND s.enabled"
    " JOIN public.organization_business_identity_assignment a ON a.organization_id=i.organization_id"
    " AND a.business_identity_id=i.id AND a.function_key=i.function_key"
    " AND a.status='active' AND a.ended_at IS NULL"
    " WHERE i.organization_id=$1 AND i.id=$2 AND i.function_key='customer_service' AND i.status='active'"
>>).

-type fence() :: {binary(), pos_integer(), binary()}.

-spec lock_tx(pid(), pos_integer(), pos_integer()) -> ok | {error, term()}.
lock_tx(Conn, Org, Identity) ->
    journal_revision_repo:lock_tx(Conn, key(Org, Identity)).

-spec prepare_tx(pid(), pos_integer(), pos_integer()) -> ok | {error, term()}.
prepare_tx(Conn, Org, Identity) ->
    case lock_tx(Conn, Org, Identity) of
        ok ->
            case ownership(Conn, Org, Identity) of
                {ok, false} -> ok;
                {ok, true} -> prepare_owned(Conn, Org, Identity);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

ownership(Conn, Org, Identity) ->
    case elib_pg:query(Conn, ?OWNERSHIP_COLUMN, []) of
        {ok, [#{<<"installed">> := false}]} -> {ok, false};
        {ok, [#{<<"installed">> := true}]} -> read_ownership(Conn, Org, Identity);
        {ok, _} -> {error, cs_seat_ownership_unavailable};
        {error, _} = Error -> Error
    end.

read_ownership(Conn, Org, Identity) ->
    case elib_pg:query(Conn, ?OWNERSHIP, [Org, Identity]) of
        {ok, [#{<<"journal_cs_seat_owned">> := Owned}]} when is_boolean(Owned) -> {ok, Owned};
        {ok, []} -> {ok, false};
        {ok, _} -> {error, cs_seat_ownership_unavailable};
        {error, _} = Error -> Error
    end.

prepare_owned(Conn, Org, Identity) ->
    try journal_revision_guard:prepare_tx(Conn, key(Org, Identity), snapshot(Org, Identity)) of
        Revision when is_integer(Revision), Revision > 0 ->
            Scope = <<(integer_to_binary(Org))/binary, $:, (integer_to_binary(Identity))/binary>>,
            case
                elib_pg:query(
                    Conn, <<"SELECT set_config('imboy.cs_seat_journal_prepared',$1,true)">>, [Scope]
                )
            of
                {ok, [_]} -> ok;
                {ok, _} -> {error, cs_seat_guard_unavailable};
                {error, _} = Error -> Error
            end
    catch
        throw:{abort_tx, Reason} -> {error, {cs_seat_guard_unavailable, Reason}}
    end.

-spec verified_tx(pid(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, fence()} | {error, term()}.
verified_tx(Conn, Org, Identity, Actor) when
    is_integer(Actor), Actor > 0, Actor =< 16#7FFFFFFFFFFFFFFF
->
    Key = key(Org, Identity),
    case journal_revision_guard:verified_revision_tx(Conn, Key, snapshot(Org, Identity)) of
        {ok, Revision, Value} -> check(Key, Revision, Value, Actor);
        {error, _} = Error -> Error
    end.

-spec precondition(pos_integer(), pos_integer(), pos_integer()) -> {ok, fence()} | {error, term()}.
precondition(Org, Identity, Actor) when
    is_integer(Actor), Actor > 0, Actor =< 16#7FFFFFFFFFFFFFFF
->
    Key = key(Org, Identity),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, Revision, Value}}} -> check(Key, Revision, Value, Actor);
        {ok, #{Key := {pending, _}}} -> {error, revision_guard_pending};
        {ok, _} -> {error, cs_seat_guard_unavailable};
        {error, _} = Error -> Error
    end.

snapshot(Org, Identity) ->
    fun(Conn) ->
        case elib_pg:query(Conn, ?SNAPSHOT, [Org, Identity]) of
            {ok, [#{<<"actor">> := Actor}]} when
                is_integer(Actor), Actor > 0, Actor =< 16#7FFFFFFFFFFFFFFF
            ->
                {ok, <<1, 1, Actor:64>>};
            {ok, []} ->
                {ok, <<1, 0>>};
            {ok, _} ->
                {error, invalid_cs_seat_authority};
            {error, _} = Error ->
                Error
        end
    end.

check(Key, Revision, <<1, 1, Actor:64>> = Value, Actor) when
    is_integer(Revision), Revision > 0
->
    {ok, {Key, Revision, Value}};
check(_, _, <<1, 0>>, _) ->
    {error, cs_seat_inactive};
check(_, _, <<1, 1, Other:64>>, Actor) when
    Other > 0, Other =< 16#7FFFFFFFFFFFFFFF, Other =/= Actor
->
    {error, cs_seat_assignment_changed};
check(_, _, _, _) ->
    {error, invalid_cs_seat_authority}.

key(Org, Identity) when
    is_integer(Org),
    Org > 0,
    Org =< 16#7FFFFFFFFFFFFFFF,
    is_integer(Identity),
    Identity > 0,
    Identity =< 16#7FFFFFFFFFFFFFFF
->
    <<"cs-seat:", (integer_to_binary(Org))/binary, $:, (integer_to_binary(Identity))/binary>>.
