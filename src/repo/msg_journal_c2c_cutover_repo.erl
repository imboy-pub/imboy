-module(msg_journal_c2c_cutover_repo).
-moduledoc "Durable preparation of per-conversation Journal C2C cutover origins.".
-export([prepare/4, activate/3, active_mapping/1, validate_high_water/2]).

%% Prepare is serialized by the same advisory lock used by legacy C2C sequence allocation.
%% It records a mapping only; it does not activate Journal ownership.
% MVP 0.3 C2C partitions start at Journal sequence 1.
% This keeps PG and Journal checkpoints aligned until offset seeding exists.
-spec prepare(pos_integer(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
prepare(FromUid, ToUid, Epoch, JournalStartSeq)
    when is_integer(FromUid), FromUid > 0, is_integer(ToUid), ToUid > 0,
         FromUid =/= ToUid, is_integer(Epoch), Epoch > 0,
         is_integer(JournalStartSeq), JournalStartSeq =:= 1 ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, FromUid, ToUid),
    tx_result(elib_pg:with_tx(fun(Conn) ->
        lock_conversation(Conn, Key),
        HighWater = legacy_high_water(Conn, Key, FromUid, ToUid),
        ConvStart = HighWater + 1,
        Sql = <<
            "INSERT INTO public.msg_journal_c2c_cutover ",
            "(partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq,state) ",
            "VALUES ($1,$2,$3,$4,$5,'prepared') ON CONFLICT (partition_key,cutover_epoch) DO NOTHING"
        >>,
        case elib_pg:execute(Conn, Sql, [Key, Epoch, JournalStartSeq, ConvStart, HighWater]) of
            {ok, _} -> verify_prepared(Conn, Key, Epoch, JournalStartSeq, ConvStart, HighWater);
            {error, UpdateReason} -> elib_pg:abort({rollback, UpdateReason})
        end
    end));
prepare(_, _, _, _) ->
    {error, invalid_cutover_arguments}.

%% Activation takes the same conversation lock as legacy C2C acceptance.
%% It waits for in-flight legacy transactions, then atomically fences future ones.
-spec activate(pos_integer(), pos_integer(), pos_integer()) -> ok | {error, term()}.
activate(FromUid, ToUid, Epoch)
    when is_integer(FromUid), FromUid > 0, is_integer(ToUid), ToUid > 0,
         FromUid =/= ToUid, is_integer(Epoch), Epoch > 0 ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, FromUid, ToUid),
    case tx_result(elib_pg:with_tx(fun(Conn) ->
        lock_conversation(Conn, Key),
        Mapping = load_for_activation(Conn, Key, Epoch),
        CurrentHighWater = legacy_high_water(Conn, Key, FromUid, ToUid),
        ExpectedHighWater = maps:get(<<"legacy_high_water_seq">>, Mapping),
        case validate_high_water(ExpectedHighWater, CurrentHighWater) of
            ok -> ok;
            {error, HighWaterReason} -> elib_pg:abort({rollback, HighWaterReason})
        end,
        case maps:get(<<"state">>, Mapping) of
            <<"active">> ->
                %% Retry after PG activation but a lost Journal response.
                ok;
            <<"prepared">> ->
                case elib_pg:execute(Conn,
                    <<"UPDATE public.msg_journal_c2c_cutover ",
                      "SET state='active', activated_at=clock_timestamp() ",
                      "WHERE partition_key=$1 AND cutover_epoch=$2 AND state='prepared'">>,
                    [Key, Epoch]) of
                    {ok, 1} -> ok;
                    {ok, 0} -> elib_pg:abort({rollback, cutover_mapping_not_prepared});
                    {ok, Count} -> elib_pg:abort({rollback, {unexpected_cutover_activation_count, Count}});
                    {error, Reason} -> elib_pg:abort({rollback, Reason})
                end;
            OtherState ->
                elib_pg:abort({rollback, {invalid_cutover_state, OtherState}})
        end
    end)) of
        ok -> publish_cutover_to_journal(Key, Epoch);
        {error, _} = Error -> Error
    end;
activate(_, _, _) ->
    {error, invalid_cutover_activation_arguments}.

publish_cutover_to_journal(Key, Epoch) ->
    case {application:get_env(imboy, journal_lease_tenant),
          active_mapping(Key)} of
        {{ok, {dedicated, Tenant}}, {ok, Mapping}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            JournalStart = maps:get(<<"journal_start_seq">>, Mapping),
            ConvStart = maps:get(<<"conv_start_seq">>, Mapping),
            HighWater = maps:get(<<"legacy_high_water_seq">>, Mapping),
            case imboy_journal:activate_partition_cutover(
                Key, Tenant, Epoch, JournalStart, ConvStart, HighWater, 5000
            ) of
                {ok, {ok, _}, _Leader} -> ok;
                {ok, {error, Reason}, _Leader} -> {error, {journal_cutover_rejected, Reason}};
                {timeout, _} -> {error, journal_cutover_outcome_unknown};
                Other -> {error, {journal_cutover_unavailable, Other}}
            end;
        {{ok, _}, {error, _} = Error} -> Error;
        _ -> {error, journal_cutover_tenant_unavailable}
    end.

-spec validate_high_water(non_neg_integer(), non_neg_integer()) -> ok | {error, term()}.
validate_high_water(Expected, Current)
    when is_integer(Expected), Expected >= 0, is_integer(Current), Current >= 0 ->
    case Expected =:= Current of
        true -> ok;
        false -> {error, {legacy_high_water_changed_since_prepare, Expected, Current}}
    end;
validate_high_water(_, _) ->
    {error, invalid_legacy_high_water}.

load_for_activation(Conn, Key, Epoch) ->
    Sql = <<"SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,",
            "legacy_high_water_seq,state FROM public.msg_journal_c2c_cutover ",
            "WHERE partition_key=$1 AND cutover_epoch=$2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Key, Epoch]) of
        {ok, [#{<<"state">> := State} = Mapping]}
            when State =:= <<"prepared">>; State =:= <<"active">> -> Mapping;
        {ok, [_]} -> elib_pg:abort({rollback, cutover_mapping_not_prepared});
        {ok, []} -> elib_pg:abort({rollback, cutover_mapping_not_found});
        {ok, Other} -> elib_pg:abort({rollback, {ambiguous_cutover_mapping, Other}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

-spec active_mapping(binary()) -> {ok, map()} | {error, term()}.
active_mapping(PartitionKey) when is_binary(PartitionKey) ->
    case elib_pg:query(
        <<"SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq ",
          "FROM public.msg_journal_c2c_cutover WHERE partition_key=$1 AND state='active' LIMIT 2">>,
        [PartitionKey]
    ) of
        {ok, [Mapping]} -> {ok, Mapping};
        {ok, []} -> {error, no_active_cutover};
        {ok, _} -> {error, ambiguous_active_cutover};
        {error, Reason} -> {error, Reason}
    end;
active_mapping(_) ->
    {error, invalid_partition_key}.

lock_conversation(Conn, Key) ->
    case elib_pg:query(Conn,
        <<"SELECT pg_advisory_xact_lock(hashtextextended('c2c_order:' || $1, 0))">>, [Key]) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

legacy_high_water(Conn, Key, FromUid, ToUid) ->
    Sql = <<
        "SELECT greatest(",
        "coalesce((SELECT seq FROM public.msg_store_seq WHERE conv_key=$1),0),",
        "coalesce((SELECT max(conv_seq) FROM public.msg_store WHERE chat_type='c2c' AND conv_key=$1),0),",
        "coalesce((SELECT max(conv_seq) FROM public.msg_store_staging WHERE type='c2c' ",
        "AND least(from_id,to_id)=$2 AND greatest(from_id,to_id)=$3),0),",
        "coalesce((SELECT max(conv_seq) FROM public.msg_c2c ",
        "WHERE least(from_id,to_id)=$2 AND greatest(from_id,to_id)=$3),0)",
        ") AS high_water"
    >>,
    case elib_pg:query(Conn, Sql, [Key, min(FromUid, ToUid), max(FromUid, ToUid)]) of
        {ok, [#{<<"high_water">> := HighWater}]} when is_integer(HighWater), HighWater >= 0 -> HighWater;
        {ok, Other} -> elib_pg:abort({rollback, {invalid_legacy_high_water_result, Other}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

verify_prepared(Conn, Key, Epoch, JournalStart, ConvStart, HighWater) ->
    Sql = <<
        "SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq,state ",
        "FROM public.msg_journal_c2c_cutover WHERE partition_key=$1 AND cutover_epoch=$2 FOR UPDATE"
    >>,
    case elib_pg:query(Conn, Sql, [Key, Epoch]) of
        {ok, [#{<<"journal_start_seq">> := JournalStart, <<"conv_start_seq">> := ConvStart,
                <<"legacy_high_water_seq">> := HighWater, <<"state">> := <<"prepared">>} = Mapping]} ->
            {ok, Mapping};
        {ok, [_]} -> elib_pg:abort({rollback, cutover_epoch_conflict});
        {ok, []} -> elib_pg:abort({rollback, cutover_mapping_not_persisted});
        {ok, Other} -> elib_pg:abort({rollback, {ambiguous_cutover_mapping, Other}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

tx_result({rollback, Reason}) -> {error, Reason};
tx_result({error, Reason}) -> {error, Reason};
tx_result(Other) -> Other.