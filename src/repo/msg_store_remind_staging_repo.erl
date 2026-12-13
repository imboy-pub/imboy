-module(msg_store_remind_staging_repo).
-moduledoc "Durable S2C staging row of a scheduled reminder, written in the reminder transaction.".

-export([stage_schedule_remind_tx/5]).

%% The reminder terminal state and its durable S2C staging row must commit together.
%% The same (type, msg_id) is an idempotent replay only when recipient, action and
%% payload are all unchanged; anything else is reported as an identity conflict.
-spec stage_schedule_remind_tx(
    epgsql:connection() | pid(), binary(), integer(), jsone:json_value(), integer() | binary()
) ->
    {ok, integer()} | {error, term()}.
stage_schedule_remind_tx(Conn, MsgId, ToId, Payload, CreatedAt) ->
    Row = msg_store_repo:single_staging_row(
        <<"s2c">>,
        MsgId,
        <<>>,
        <<"schedule_remind">>,
        null,
        jsone:encode(Payload, [native_utf8]),
        0,
        ToId,
        CreatedAt,
        CreatedAt,
        <<>>,
        elib_dt:to_rfc3339(elib_dt:millisecond(), millisecond, "Z"),
        null
    ),
    {Sql, Params} = elib_pg_sql:insert(msg_store_repo:tablename(), Row),
    Match =
        <<" ON CONFLICT (type,msg_id) DO UPDATE SET id=msg_store_staging.id ",
            "WHERE msg_store_staging.to_id=EXCLUDED.to_id AND msg_store_staging.action=EXCLUDED.action ",
            "AND msg_store_staging.payload=EXCLUDED.payload RETURNING id">>,
    case elib_pg:query(Conn, <<Sql/binary, Match/binary>>, Params) of
        {ok, [#{<<"id">> := Id}]} -> {ok, Id};
        {ok, []} -> {error, staging_identity_conflict};
        {error, _} = Error -> Error
    end.
