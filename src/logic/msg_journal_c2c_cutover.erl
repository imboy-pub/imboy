-module(msg_journal_c2c_cutover).
-moduledoc "Resume a committed C2C PostgreSQL fence through idempotent Ra activation.".

-export([ensure/3, backfill/2]).

-spec ensure(pos_integer(), pos_integer(), timeout()) -> {ok, map()} | {error, term()}.
ensure(From, To, Timeout) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128
        ->
            case msg_journal_c2c_cutover_repo:ensure_fence(From, To) of
                {ok, Mapping} -> activate(Mapping, Tenant, Timeout);
                {error, _} = Error -> Error
            end;
        _ ->
            {error, journal_cutover_tenant_unavailable}
    end.

activate(
    #{
        <<"partition_key">> := Key,
        <<"cutover_epoch">> := Epoch,
        <<"journal_start_seq">> := JournalStart,
        <<"conv_start_seq">> := ConvStart,
        <<"legacy_high_water_seq">> := HighWater
    },
    Tenant,
    Timeout
) ->
    case
        msg_journal_route:request(activate_partition_cutover, [
            Key, Tenant, Epoch, JournalStart, ConvStart, HighWater, Timeout
        ])
    of
        {ok, {ok, Mapping}, _} -> {ok, Mapping};
        {ok, {error, Reason}, _} -> {error, Reason};
        _ -> {error, journal_cutover_unavailable}
    end.

%% Operator entry point. The returned cursor advances only over successes;
%% resume from it after an interruption or after fixing a reported conflict.
-spec backfill(binary(), pos_integer()) -> {ok, map()} | {error, term()}.
backfill(After, Limit) when is_binary(After), is_integer(Limit), Limit > 0, Limit =< 100 ->
    case msg_journal_c2c_cutover_repo:backfill_keys(After, Limit) of
        {ok, Rows} -> backfill_rows(Rows, After, 0, length(Rows) < Limit);
        {error, _} = Error -> Error
    end;
backfill(_, _) ->
    {error, invalid_page}.

backfill_rows([], Cursor, Count, Done) ->
    {ok, #{cursor => Cursor, activated => Count, done => Done}};
backfill_rows([#{<<"partition_key">> := Key} | Rest], Cursor, Count, Done) ->
    case backfill_key(Key) of
        {ok, _} -> backfill_rows(Rest, Key, Count + 1, Done);
        {error, Reason} -> {error, #{cursor => Cursor, partition => Key, reason => Reason}}
    end.

backfill_key(<<"c2c:", Peers/binary>>) ->
    case binary:split(Peers, <<":">>, [global]) of
        [From, To] ->
            try
                ensure(binary_to_integer(From), binary_to_integer(To), 5000)
            catch
                error:badarg -> {error, invalid_partition_key}
            end;
        _ ->
            {error, invalid_partition_key}
    end;
backfill_key(_) ->
    {error, invalid_partition_key}.
