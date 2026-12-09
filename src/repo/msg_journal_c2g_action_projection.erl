-module(msg_journal_c2g_action_projection).
-moduledoc "Persist the committed C2G action envelope with its projection checkpoint.".

-export([project/4]).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, Seq, #{
    event_type := <<"message.c2g.action.v1">>,
    schema_version := 1,
    event_id := Id,
    idempotency_key := Id,
    producer_id := Producer,
    payload := Payload
}) ->
    case decode(Partition, Id, Producer, Payload) of
        {ok, {Group, Epoch, Actor, RequestId, Kind, Target}} ->
            insert(Conn, [Group, Seq, Id, Epoch, Actor, RequestId, Target, Kind, Payload]);
        error ->
            elib_pg:abort({rollback, invalid_group_action_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_group_action_event}).

decode(Partition, Id, Producer, Payload) when is_binary(Payload), byte_size(Payload) =< 66560 ->
    try binary_to_term(Payload, [safe, used]) of
        {
            {Group, Epoch, Actor, #{kind := Kind, id := RequestId, target := Target} = Request},
            Used
        } when
            Used =:= byte_size(Payload),
            (Kind =:= read orelse Kind =:= edit orelse Kind =:= revoke)
        ->
            case imboy_journal_group_auth:action_event(Group, Epoch, Request, #{actor => Actor}) of
                {ok, #{
                    partition_key := Partition,
                    event_id := Id,
                    producer_id := Producer,
                    payload := Payload
                }} ->
                    {ok, {Group, Epoch, Actor, RequestId, atom_to_binary(Kind), Target}};
                _ ->
                    error
            end;
        _ ->
            error
    catch
        error:badarg -> error
    end;
decode(_, _, _, _) ->
    error.

insert(Conn, Params) ->
    Sql =
        <<"INSERT INTO public.c2g_action_journal ",
            "(group_id,partition_seq,event_id,cutover_epoch,actor_id,request_id,target_event_id,action_kind,action_payload) ",
            "VALUES ($1,$2,$3,$4,$5,$6,$7,$8,$9)">>,
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        {error, Reason} -> elib_pg:abort({rollback, Reason})
    end.
