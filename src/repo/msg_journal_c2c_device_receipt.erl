-module(msg_journal_c2c_device_receipt).
-moduledoc "Project a receipt for one C2C source event and authenticated device.".

-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, _Seq, #{
    event_type := <<"sync.c2c_device_ack.v1">>,
    schema_version := 1,
    event_id := Id,
    idempotency_key := Id,
    producer_id := Producer,
    payload := Payload
}) ->
    case decode(Partition, Id, Producer, Payload) of
        {ok, Params} ->
            Sql =
                <<"INSERT INTO public.c2c_device_receipt ",
                    "(tenant_id,user_id,device_id,target_event_id) VALUES ($1,$2,$3,$4) ",
                    "ON CONFLICT (tenant_id,user_id,device_id,target_event_id) DO NOTHING">>,
            case elib_pg:execute(Conn, Sql, Params) of
                {ok, _} -> ok;
                {error, Reason} -> elib_pg:abort({rollback, Reason})
            end;
        error ->
            elib_pg:abort({rollback, invalid_c2c_device_receipt})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_c2c_device_receipt}).

decode(Partition, Id, Producer, Payload) when is_binary(Payload), byte_size(Payload) =< 1024 ->
    try binary_to_term(Payload, [safe, used]) of
        {{Tenant, User, Device, Target}, Used} when
            Used =:= byte_size(Payload),
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128,
            is_integer(User),
            User > 0,
            User =< 16#7fffffffffffffff,
            is_binary(Device),
            byte_size(Device) > 0,
            byte_size(Device) =< 256,
            is_binary(Target),
            byte_size(Target) > 0,
            byte_size(Target) =< 256
        ->
            %% Match the Journal v29 wire identity and its sharded receipt lane.
            Digest = binary:encode_hex(crypto:hash(sha256, Payload)),
            Bucket = integer_to_binary(erlang:phash2({Tenant, User}, 64)),
            case
                {
                    <<"c2cack:", Bucket/binary>>,
                    <<"c2c-device-ack:", Digest/binary>>,
                    integer_to_binary(User)
                }
            of
                {Partition, Id, Producer} -> {ok, [Tenant, User, Device, Target]};
                _ -> error
            end;
        _ ->
            error
    catch
        error:badarg -> error
    end;
decode(_, _, _, _) ->
    error.
