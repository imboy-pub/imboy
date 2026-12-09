-module(msg_journal_c2c_cutover_repo).
-moduledoc "Durable preparation of per-conversation Journal C2C cutover origins.".
-export([
    prepare/4, activate/3, active_mapping/1, ensure_fence/2, backfill_keys/2, validate_high_water/2
]).

%% Prepare is serialized by the same advisory lock used by legacy C2C sequence allocation.
%% It records a mapping only; it does not activate Journal ownership.
% MVP 0.3 C2C partitions start at Journal sequence 1.
% This keeps PG and Journal checkpoints aligned until offset seeding exists.
-spec prepare(pos_integer(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
prepare(FromUid, ToUid, Epoch, JournalStartSeq) when
    is_integer(FromUid),
    FromUid > 0,
    is_integer(ToUid),
    ToUid > 0,
    FromUid =/= ToUid,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(JournalStartSeq),
    JournalStartSeq =:= 1
->
    Key = msg_archive_repo:conv_key(<<"c2c">>, FromUid, ToUid),
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            lock_conversation(Conn, Key),
            HighWater = legacy_high_water(Conn, Key, FromUid, ToUid),
            prepare_tx(Conn, Key, Epoch, JournalStartSeq, HighWater)
        end)
    );
prepare(_, _, _, _) ->
    {error, invalid_cutover_arguments}.

%% Activation takes the same conversation lock as legacy C2C acceptance.
%% It waits for in-flight legacy transactions, then atomically fences future ones.
-spec activate(pos_integer(), pos_integer(), pos_integer()) -> ok | {error, term()}.
activate(FromUid, ToUid, Epoch) when
    is_integer(FromUid),
    FromUid > 0,
    is_integer(ToUid),
    ToUid > 0,
    FromUid =/= ToUid,
    is_integer(Epoch),
    Epoch > 0
->
    Key = msg_archive_repo:conv_key(<<"c2c">>, FromUid, ToUid),
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            lock_conversation(Conn, Key),
            Mapping = load_prepared(Conn, Key, Epoch),
            CurrentHighWater = legacy_high_water(Conn, Key, FromUid, ToUid),
            ExpectedHighWater = maps:get(<<"legacy_high_water_seq">>, Mapping),
            case validate_high_water(ExpectedHighWater, CurrentHighWater) of
                ok -> ok;
                {error, HighWaterReason} -> elib_pg:abort({rollback, HighWaterReason})
            end,
            activate_tx(Conn, Key, Epoch)
        end)
    );
activate(_, _, _) ->
    {error, invalid_cutover_activation_arguments}.

%% One transaction owns the sequence boundary and leaves a reusable fence
%% behind before Ra is contacted. Never reopen an explicitly retired mapping.
-spec ensure_fence(pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
ensure_fence(From, To) when is_integer(From), From > 0, is_integer(To), To > 0, From =/= To ->
    Key = msg_archive_repo:conv_key(<<"c2c">>, From, To),
    tx_result(
        elib_pg:with_tx(fun(Conn) ->
            lock_conversation(Conn, Key),
            Sql =
                <<"SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,",
                    "legacy_high_water_seq,state FROM public.msg_journal_c2c_cutover ",
                    "WHERE partition_key=$1 ORDER BY (state='active') DESC,(state='retired') DESC,cutover_epoch DESC LIMIT 1">>,
            case elib_pg:query(Conn, Sql, [Key]) of
                {ok, [#{<<"state">> := <<"active">>} = Mapping]} ->
                    {ok, Mapping};
                {ok, [#{<<"state">> := <<"retired">>}]} ->
                    elib_pg:abort({rollback, cutover_retired});
                {ok, Rows} ->
                    fence_prepared(Conn, Key, legacy_high_water(Conn, Key, From, To), Rows);
                {error, Reason} ->
                    elib_pg:abort({rollback, Reason})
            end
        end)
    );
ensure_fence(_, _) ->
    {error, invalid_cutover_arguments}.

fence_prepared(Conn, Key, HighWater, [
    #{
        <<"state">> := <<"prepared">>,
        <<"cutover_epoch">> := Epoch,
        <<"legacy_high_water_seq">> := HighWater,
        <<"journal_start_seq">> := 1
    } = Mapping
]) ->
    ok = activate_tx(Conn, Key, Epoch),
    {ok, Mapping#{<<"state">> := <<"active">>}};
fence_prepared(Conn, Key, HighWater, Rows) ->
    Epoch =
        case Rows of
            [] -> 1;
            [#{<<"cutover_epoch">> := Latest}] -> Latest + 1
        end,
    {ok, Mapping} = prepare_tx(Conn, Key, Epoch, 1, HighWater),
    ok = activate_tx(Conn, Key, Epoch),
    {ok, Mapping#{<<"state">> := <<"active">>}}.

%% Include historical rows even if their sequence allocator row is missing.
-spec backfill_keys(binary(), pos_integer()) -> {ok, [map()]} | {error, term()}.
backfill_keys(After, Limit) ->
    elib_pg:query(
        <<"SELECT partition_key FROM (",
            "SELECT conv_key AS partition_key FROM public.msg_store_seq WHERE conv_key LIKE 'c2c:%' ",
            "UNION SELECT conv_key FROM public.msg_store WHERE chat_type='c2c' ",
            "UNION SELECT 'c2c:' || least(from_id,to_id)::text || ':' || greatest(from_id,to_id)::text ",
            "FROM public.msg_store_staging WHERE type='c2c' AND from_id>0 AND to_id>0 AND from_id<>to_id ",
            "UNION SELECT 'c2c:' || least(from_id,to_id)::text || ':' || greatest(from_id,to_id)::text ",
            "FROM public.msg_c2c WHERE from_id>0 AND to_id>0 AND from_id<>to_id ",
            "UNION SELECT partition_key FROM public.msg_journal_c2c_cutover ",
            "WHERE state IN ('prepared','active')) AS candidates ",
            "WHERE partition_key > $1 ORDER BY partition_key LIMIT $2">>,
        [After, Limit]
    ).

prepare_tx(Conn, Key, Epoch, JournalStartSeq, HighWater) ->
    ConvStart = HighWater + 1,
    Sql = <<
        "INSERT INTO public.msg_journal_c2c_cutover ",
        "(partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq,state) ",
        "VALUES ($1,$2,$3,$4,$5,'prepared') ON CONFLICT (partition_key,cutover_epoch) DO NOTHING"
    >>,
    case elib_pg:execute(Conn, Sql, [Key, Epoch, JournalStartSeq, ConvStart, HighWater]) of
        {ok, _} -> verify_prepared(Conn, Key, Epoch, JournalStartSeq, ConvStart, HighWater);
        {error, UpdateReason} -> elib_pg:abort({rollback, UpdateReason})
    end.

activate_tx(Conn, Key, Epoch) ->
    case
        elib_pg:execute(
            Conn,
            <<"UPDATE public.msg_journal_c2c_cutover ",
                "SET state='active', activated_at=clock_timestamp() ",
                "WHERE partition_key=$1 AND cutover_epoch=$2 AND state='prepared'">>,
            [Key, Epoch]
        )
    of
        {ok, 1} -> ok;
        {ok, 0} -> elib_pg:abort({rollback, cutover_mapping_not_prepared});
        {ok, Count} -> elib_pg:abort({rollback, {unexpected_cutover_activation_count, Count}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

-spec validate_high_water(non_neg_integer(), non_neg_integer()) -> ok | {error, term()}.
validate_high_water(Expected, Current) when
    is_integer(Expected), Expected >= 0, is_integer(Current), Current >= 0
->
    case Expected =:= Current of
        true -> ok;
        false -> {error, {legacy_high_water_changed_since_prepare, Expected, Current}}
    end;
validate_high_water(_, _) ->
    {error, invalid_legacy_high_water}.

load_prepared(Conn, Key, Epoch) ->
    Sql =
        <<"SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,",
            "legacy_high_water_seq,state FROM public.msg_journal_c2c_cutover ",
            "WHERE partition_key=$1 AND cutover_epoch=$2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Key, Epoch]) of
        {ok, [#{<<"state">> := <<"prepared">>} = Mapping]} -> Mapping;
        {ok, [_]} -> elib_pg:abort({rollback, cutover_mapping_not_prepared});
        {ok, []} -> elib_pg:abort({rollback, cutover_mapping_not_found});
        {ok, Other} -> elib_pg:abort({rollback, {ambiguous_cutover_mapping, Other}});
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.

-spec active_mapping(binary()) -> {ok, map()} | {error, term()}.
active_mapping(PartitionKey) when is_binary(PartitionKey) ->
    case
        elib_pg:query(
            <<"SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq ",
                "FROM public.msg_journal_c2c_cutover WHERE partition_key=$1 AND state='active' LIMIT 2">>,
            [PartitionKey]
        )
    of
        {ok, [Mapping]} -> {ok, Mapping};
        {ok, []} -> {error, no_active_cutover};
        {ok, _} -> {error, ambiguous_active_cutover};
        {error, Reason} -> {error, Reason}
    end;
active_mapping(_) ->
    {error, invalid_partition_key}.

lock_conversation(Conn, Key) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT pg_advisory_xact_lock(hashtextextended('c2c_order:' || $1, 0))">>,
            [Key]
        )
    of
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
        {ok, [#{<<"high_water">> := HighWater}]} when is_integer(HighWater), HighWater >= 0 ->
            HighWater;
        {ok, Other} ->
            elib_pg:abort({rollback, {invalid_legacy_high_water_result, Other}});
        {error, Reason} ->
            elib_pg:abort({rollback, Reason})
    end.

verify_prepared(Conn, Key, Epoch, JournalStart, ConvStart, HighWater) ->
    Sql = <<
        "SELECT partition_key,cutover_epoch,journal_start_seq,conv_start_seq,legacy_high_water_seq,state ",
        "FROM public.msg_journal_c2c_cutover WHERE partition_key=$1 AND cutover_epoch=$2 FOR UPDATE"
    >>,
    case elib_pg:query(Conn, Sql, [Key, Epoch]) of
        {ok, [
            #{
                <<"journal_start_seq">> := JournalStart,
                <<"conv_start_seq">> := ConvStart,
                <<"legacy_high_water_seq">> := HighWater,
                <<"state">> := <<"prepared">>
            } = Mapping
        ]} ->
            {ok, Mapping};
        {ok, [_]} ->
            elib_pg:abort({rollback, cutover_epoch_conflict});
        {ok, []} ->
            elib_pg:abort({rollback, cutover_mapping_not_persisted});
        {ok, Other} ->
            elib_pg:abort({rollback, {ambiguous_cutover_mapping, Other}});
        {error, Reason} ->
            elib_pg:abort({rollback, Reason})
    end.

tx_result({rollback, Reason}) -> {error, Reason};
tx_result({error, Reason}) -> {error, Reason};
tx_result(Other) -> Other.
