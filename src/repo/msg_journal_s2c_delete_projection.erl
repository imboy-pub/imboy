-module(msg_journal_s2c_delete_projection).
-moduledoc """
Apply a committed S2C delete to the PostgreSQL business rows.

This runs inside the projector transaction, so the delete and the checkpoint
commit together: a batch is never acknowledged before the rows it names are
gone, and a batch replayed after a crash deletes nothing twice.

The event id is recomputed from the retained intent fields and compared with the
committed one. A stored event whose identity does not follow from its own body
is refused, even when every envelope byte looks plausible.
""".

-export([project/4]).

-define(TYPE, <<"message.s2c.delete.v1">>).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, _Seq, #{
    event_type := ?TYPE,
    schema_version := 1,
    event_id := Id,
    idempotency_key := Id,
    partition_key := Partition,
    payload := Payload
}) ->
    case decode(Id, Partition, Payload) of
        {ok, Action, Actor, Target} ->
            delete(Conn, Action, Actor, Target);
        error ->
            elib_pg:abort({rollback, invalid_s2c_delete_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_s2c_delete_event}).

decode(Id, Partition, Payload) when is_binary(Payload), byte_size(Payload) =< 4096 ->
    try binary_to_term(Payload, [safe, used]) of
        {Body, Used} when is_map(Body), Used =:= byte_size(Payload) ->
            intent(Id, Partition, Body);
        _ ->
            error
    catch
        error:badarg -> error
    end;
decode(_, _, _) ->
    error.

intent(Id, Partition, Body) ->
    case Body of
        #{
            action := Action,
            actor := Actor,
            scope := Scope,
            target := Target,
            source_partition := Source,
            source_epoch := Epoch,
            tenant := Tenant
        } when
            is_binary(Action),
            is_integer(Actor),
            Actor > 0,
            is_integer(Scope),
            Scope > 0,
            is_binary(Target),
            byte_size(Target) > 0,
            is_binary(Source),
            byte_size(Source) > 0,
            is_integer(Epoch),
            Epoch > 0,
            is_binary(Tenant),
            byte_size(Tenant) > 0
        ->
            case
                {
                    known(Action),
                    Partition =:= <<"s2cdel:", Source/binary>>,
                    Id =:= expected(Tenant, Epoch, Action, Actor, Scope, Target)
                }
            of
                {true, true, true} -> {ok, Action, Actor, Target};
                _ -> error
            end;
        _ ->
            error
    end.

known(<<"C2C_DEL_EVERYONE">>) -> true;
known(<<"C2G_DEL_FOR_ME">>) -> true;
known(<<"C2G_DEL_EVERYONE">>) -> true;
known(_) -> false.

%% Same derivation the machine used when it assigned the id.
expected(Tenant, Epoch, Action, Actor, Scope, Target) ->
    Hash = crypto:hash(
        sha256,
        term_to_binary(
            {Tenant, Epoch, Action, Actor, Scope, Target},
            [deterministic, {minor_version, 2}]
        )
    ),
    <<"s2cdel:", (binary:encode_hex(Hash))/binary>>.

%% Ownership was already decided by the machine from the retained source
%% witness, so a replay that finds no row is the normal idempotent case rather
%% than a refusal.
delete(Conn, <<"C2C_DEL_EVERYONE">>, Actor, Target) ->
    exec(
        Conn,
        <<"DELETE FROM ">>,
        <<"msg_c2c">>,
        <<" WHERE msg_id = $1 AND from_id = $2">>,
        [Target, Actor]
    );
delete(Conn, <<"C2G_DEL_EVERYONE">>, Actor, Target) ->
    exec(
        Conn,
        <<"DELETE FROM ">>,
        <<"msg_c2g">>,
        <<" WHERE msg_id = $1 AND from_id = $2">>,
        [Target, Actor]
    );
delete(Conn, <<"C2G_DEL_FOR_ME">>, Actor, Target) ->
    exec(
        Conn,
        <<"DELETE FROM ">>,
        <<"msg_c2g_timeline">>,
        <<" WHERE to_uid = $1 AND msg_id = $2">>,
        [Actor, Target]
    ).

exec(Conn, Prefix, Table, Where, Params) ->
    Sql = <<Prefix/binary, (elib_pg_sql:public_tablename(Table))/binary, Where/binary>>,
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _Count} -> ok;
        {ok, _Count, _Cols} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.
