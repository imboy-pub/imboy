-module(msg_journal_c2g_device_receipt).
-moduledoc "Project the exact per-device receipt committed by the group WAL guard.".

-export([project/4]).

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
