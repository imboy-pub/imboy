-module(msg_journal_enterprise_receipt_import).
-moduledoc "Resume receipt import from a committed PG operator snapshot.".

-export([resume/2]).

-define(BATCH, 128).

%% This entry point never freezes PG. The operator supplies a connection
%% authorized to read the already committed snapshot and original messages.
%% Run on an autocommit operator connection so the seal is durable on return.
%% Set the connection statement_timeout within the operator’s timeout budget.
-spec resume(epgsql:connection(), pos_integer()) ->
    ok | {error, pg_receipt_not_frozen | invalid_receipt_origin | security_gate_closed}.
resume(Conn, Timeout) when is_integer(Timeout), Timeout > 0 ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    try
        Tenant = configured_tenant(),
        case enterprise_receipt_snapshot_repo:state(Conn) of
            {ok, pg} ->
                {error, pg_receipt_not_frozen};
            {ok, #{epoch := Epoch, total := Total} = Snapshot} ->
                resume_snapshot(
                    Conn,
                    Tenant,
                    Epoch,
                    Total,
                    maps:get(sealed_digest, Snapshot, undefined),
                    Deadline
                );
            _ ->
                {error, security_gate_closed}
        end
    catch
        throw:Gate when Gate =:= security_gate_closed; Gate =:= invalid_receipt_origin ->
            {error, Gate};
        error:undef ->
            {error, security_gate_closed}
    end;
resume(_, _) ->
    {error, security_gate_closed}.

resume_snapshot(Conn, Tenant, Epoch, Total, Sealed, Deadline) ->
    case cutover(Tenant, status, Deadline) of
        {ready, Epoch, Total, <<_:32/binary>> = Digest} ->
            seal_ready(Conn, Tenant, Epoch, Total, Digest, Sealed, Deadline);
        missing when Sealed =:= undefined ->
            Rows = read_snapshot(Conn, Tenant, Epoch, Total, Deadline),
            Digest = digest(Rows),
            ok = require_ok(cutover(Tenant, {begin_import, Epoch, Total, Digest}, Deadline)),
            finish(Conn, Tenant, Epoch, 0, Total, Digest, Rows, Deadline);
        {importing, Epoch, Total, Offset, LastKey, Expected} when
            Sealed =:= undefined, is_integer(Offset), Offset >= 0, Offset =< Total
        ->
            Rows = read_snapshot(Conn, Tenant, Epoch, Total, Deadline),
            case {digest(Rows), split_at(Offset, Rows, <<>>)} of
                {Expected, {LastKey, Remaining}} ->
                    finish(Conn, Tenant, Epoch, Offset, Total, Expected, Remaining, Deadline);
                _ ->
                    throw(security_gate_closed)
            end;
        _ ->
            {error, security_gate_closed}
    end.

seal_ready(_, _, _, _, Digest, Digest, _) ->
    ok;
seal_ready(Conn, Tenant, Epoch, Total, Digest, undefined, Deadline) ->
    case digest(read_snapshot(Conn, Tenant, Epoch, Total, Deadline)) of
        Digest -> seal_pg(Conn, Epoch, Total, Digest, Deadline);
        _ -> {error, security_gate_closed}
    end;
seal_ready(_, _, _, _, _, _, _) ->
    {error, security_gate_closed}.

read_snapshot(Conn, Tenant, Epoch, Total, Deadline) ->
    Rows = read_pages(Conn, Tenant, Epoch, Total, start, [], Deadline),
    case enterprise_receipt_snapshot_repo:state(Conn) of
        {ok, #{epoch := Epoch, total := Total} = Snapshot} when
            not is_map_key(sealed_digest, Snapshot)
        ->
            sort_rows(Rows);
        _ ->
            throw(security_gate_closed)
    end.

read_pages(Conn, Tenant, Epoch, Remaining, Cursor, Acc, Deadline) ->
    _ = remaining(Deadline),
    Limit = min(?BATCH, max(1, Remaining)),
    case enterprise_receipt_snapshot_repo:page(Conn, Epoch, Cursor, Limit) of
        {ok, [], Cursor} when Remaining =:= 0 -> Acc;
        {ok, Rows, Next} when Rows =/= [], length(Rows) =< Remaining ->
            Converted = [convert_row(Conn, Tenant, Row, Deadline) || Row <- Rows],
            read_pages(
                Conn, Tenant, Epoch, Remaining - length(Rows), Next, Converted ++ Acc, Deadline
            );
        _ ->
            throw(security_gate_closed)
    end.

convert_row(Conn, Tenant, #{<<"resource_type">> := Type} = Row, Deadline) when
    Type =:= <<"enterprise_message">>; Type =:= <<"enterprise_channel_message">>
->
    _ = remaining(Deadline),
    case
        {
            msg_journal_enterprise_idempotency:prepare_pg_receipt(Row),
            enterprise_receipt_snapshot_repo:message_origin(Conn, Row)
        }
    of
        {{ok, Receipt}, {ok, {Kind, Actor, Target}}} ->
            Receipt#{conversation => {partition(Tenant, Kind, Actor, Target), Actor, Target}};
        {_, {error, invalid_receipt_origin}} ->
            throw(invalid_receipt_origin);
        _ ->
            throw(security_gate_closed)
    end;
convert_row(_, _, Row, _) ->
    case msg_journal_enterprise_idempotency:prepare_pg_occupancy(Row) of
        {ok, Occupancy} -> Occupancy;
        _ -> throw(security_gate_closed)
    end.

partition(_, direct, Actor, Target) ->
    msg_archive_ds:conv_key_c2c(Actor, Target);
partition(_, group, _, Target) ->
    msg_archive_ds:conv_key_c2g(Target);
partition(Tenant, channel, _, Target) ->
    imboy_journal:fenced_event_partition(
        Tenant, <<"channel:", (integer_to_binary(Target))/binary>>
    ).

sort_rows(Rows) ->
    Ordered = lists:keysort(1, [{maps:get(key, Row), Row} || Row <- Rows]),
    unique(Ordered, <<>>),
    Ordered.

unique([], _) -> ok;
unique([{Key, _} | Rest], Previous) when Key > Previous -> unique(Rest, Key);
unique(_, _) -> throw(security_gate_closed).

digest(Rows) ->
    imboy_journal_enterprise_receipt_cutover:digest_rows([Row || {_, Row} <- Rows]).

split_at(0, Rows, Key) -> {Key, Rows};
split_at(N, [{Key, _} | Rest], _) when is_integer(N), N > 0 -> split_at(N - 1, Rest, Key);
split_at(_, _, _) -> throw(security_gate_closed).

finish(Conn, Tenant, Epoch, Total, Total, Digest, [], Deadline) ->
    ok = require_ok(cutover(Tenant, {ready, Epoch}, Deadline)),
    case cutover(Tenant, status, Deadline) of
        {ready, Epoch, Total, Digest} -> seal_pg(Conn, Epoch, Total, Digest, Deadline);
        _ -> {error, security_gate_closed}
    end;
finish(Conn, Tenant, Epoch, Offset, Total, Digest, Rows, Deadline) ->
    Count = min(?BATCH, Total - Offset),
    {Batch, Tail} = lists:split(Count, Rows),
    ok = require_ok(cutover(Tenant, {import, Epoch, Offset, [Row || {_, Row} <- Batch]}, Deadline)),
    finish(Conn, Tenant, Epoch, Offset + Count, Total, Digest, Tail, Deadline).

seal_pg(Conn, Epoch, Total, Digest, Deadline) ->
    _ = remaining(Deadline),
    enterprise_receipt_snapshot_repo:seal(Conn, Epoch, Total, Digest).

require_ok(ok) -> ok;
require_ok(_) -> throw(security_gate_closed).

cutover(Tenant, Command, Deadline) ->
    case
        msg_journal_route_enterprise:enterprise_receipt_cutover(
            Tenant, Command, remaining(Deadline)
        )
    of
        {ok, Result, _} -> Result;
        _ -> throw(security_gate_closed)
    end.

remaining(Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Left when Left > 0 -> Left;
        _ -> throw(security_gate_closed)
    end.

configured_tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128
        ->
            Tenant;
        _ ->
            throw(security_gate_closed)
    end.
