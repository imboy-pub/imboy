-module(msg_journal_c2g_device_receipt).
-moduledoc "Project the exact per-device receipt committed by the group WAL guard.".

-export([project/4, pending/3]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, _Seq, #{
    event_type := <<"sync.c2g_device_ack.v1">>,
    schema_version := 1,
    event_id := Id,
    producer_id := Producer,
    payload := Payload
}) ->
    case decode(Partition, Id, Producer, Payload) of
        {ok, Params} ->
            Sql =
                <<"INSERT INTO public.c2g_device_receipt ",
                    "(group_id,cutover_epoch,user_id,device_id,target_event_id,target_partition_seq) ",
                    "VALUES ($1,$2,$3,$4,$5,$6) ON CONFLICT DO NOTHING">>,
            case elib_pg:execute(Conn, Sql, Params) of
                {ok, _} -> ok;
                {error, Reason} -> elib_pg:abort({rollback, Reason})
            end;
        error ->
            elib_pg:abort({rollback, invalid_group_device_receipt})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_group_device_receipt}).

decode(Partition, Id, Producer, Payload) when is_binary(Payload), byte_size(Payload) =< 1024 ->
    try binary_to_term(Payload, [safe, used]) of
        {{Group, Epoch, User, Device, Target, Seq}, Used} when
            Used =:= byte_size(Payload),
            is_integer(Group),
            Group > 0,
            is_integer(Epoch),
            Epoch > 0,
            is_integer(User),
            User > 0,
            is_binary(Device),
            byte_size(Device) > 0,
            byte_size(Device) =< 256,
            is_binary(Target),
            byte_size(Target) > 0,
            byte_size(Target) =< 256,
            is_integer(Seq),
            Seq > 0
        ->
            ExpectedId =
                <<"group-device-ack:", (binary:encode_hex(crypto:hash(sha256, Payload)))/binary>>,
            case
                {
                    <<"c2gack:", (integer_to_binary(Group))/binary>>,
                    ExpectedId,
                    integer_to_binary(User)
                }
            of
                {Partition, Id, Producer} -> {ok, [Group, Epoch, User, Device, Target, Seq]};
                _ -> error
            end;
        _ ->
            error
    catch
        error:badarg -> error
    end;
decode(_, _, _, _) ->
    error.

%% A missing projection must never suppress delivery. The original timeline
%% has already passed the membership and entitlement checks.
-spec pending(integer() | binary(), binary(), [map()]) -> [map()].
pending(Uid, Did, Rows) when is_binary(Did), byte_size(Did) > 0, Rows =/= [] ->
    try
        Pairs = [{receipt_key(Row), Row} || Row <- Rows],
        Groups = lists:usort([G || {{G, _}, _} <- Pairs]),
        Events = lists:usort([E || {{_, E}, _} <- Pairs]),
        Sql = <<
            "SELECT r.group_id,r.target_event_id FROM public.c2g_device_receipt r "
            "JOIN public.msg_journal_c2g_cutover c ON c.group_id=r.group_id "
            "AND c.cutover_epoch=r.cutover_epoch "
            "WHERE r.user_id=$1 AND r.device_id=$2 AND r.target_event_id=ANY($3::varchar[]) "
            "AND r.group_id=ANY($4::bigint[])"
        >>,
        case elib_pg:query(Sql, [ec_cnv:to_integer(Uid), Did, Events, Groups]) of
            {ok, Receipts} ->
                Seen = maps:from_list([
                    {{G, E}, true}
                 || #{<<"group_id">> := G, <<"target_event_id">> := E} <- Receipts
                ]),
                [Row || {Key, Row} <- Pairs, not maps:is_key(Key, Seen)];
            {error, _} ->
                Rows
        end
    catch
        Class:_ ->
            logger:warning("C2G receipt lookup failed (~p)", [Class]),
            Rows
    end;
pending(_, _, Rows) ->
    Rows.

receipt_key(#{<<"to_id">> := Group, <<"msg_id">> := Id}) ->
    {Group, msg_journal_c2g_device_ack:message_event_id(Id)}.
