-module(msg_journal_s2c_device_receipt).
-moduledoc "Project guarded S2C delete receipts into the per-device delivery ledger.".

-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(
    Conn,
    Partition,
    Seq,
    #{
        partition_key := Partition,
        partition_seq := Seq,
        event_type := <<"sync.s2c_device_ack.v1">>,
        schema_version := 1,
        payload := Payload
    } = Event
) when is_binary(Payload), byte_size(Payload) =< 1024 ->
    case
        msg_journal_route:request(verify_s2c_device_ack, [Event, msg_journal_projector:timeout_ms()])
    of
        {ok, ok, _Leader} ->
            case binary_to_term(Payload, [safe, used]) of
                {{_Tenant, User, Device, Target}, Used} when Used =:= byte_size(Payload) ->
                    MsgId =
                        case Target of
                            <<"s2cnotice:", _/binary>> ->
                                msg_journal_s2c_notice:projection_id(Target, User);
                            _ ->
                                msg_s2c_ds:deterministic_msg_id(Target, User)
                        end,
                    {ok, _} = msg_delivery_repo:mark_acked_batch_tx(
                        Conn, <<"s2c">>, [MsgId], User, Device
                    ),
                    ok;
                _ ->
                    elib_pg:abort({rollback, invalid_s2c_device_receipt})
            end;
        Other ->
            elib_pg:abort({rollback, {s2c_device_receipt_not_verified, Other}})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_s2c_device_receipt}).
