-module(msg_s2c_delete_projection).
-moduledoc """
Project a guarded S2C delete event in the same database transaction as its
consumer checkpoint. The Ra receipt (including the committed fingerprint)
is verified before decoding. A generic append is never a deletion authority.
""".
-export([project/5, payload/3]).

project(Conn, Consumer, Partition, _Seq, Event) ->
    case
        msg_journal_route:request(verify_s2c_delete, [Event, msg_journal_projector:timeout_ms()])
    of
        {ok, ok, _} -> project_verified(Conn, Consumer, Partition, Event);
        Other -> elib_pg:abort({rollback, {unverified_s2c_delete, Other}})
    end.

project_verified(Conn, Consumer, <<"s2cdel:", Source/binary>>, #{
    event_type := <<"message.s2c.delete.v1">>,
    schema_version := 1,
    payload := Encoded,
    event_id := Id,
    producer_id := Producer
}) ->
    #{
        action := Action,
        actor := Actor,
        scope := Scope,
        target := Target,
        source_partition := Source,
        source_seq := SourceSeq,
        source_epoch := Epoch,
        source_index := Index,
        tenant := Tenant,
        recipients := Audience
    } = binary_to_term(Encoded, [safe]),
    true = integer_to_binary(Actor) =:= Producer,
    true = Id =:= imboy_journal_s2c_delete:event_id(Tenant, Epoch, Action, Actor, Scope, Target),
    ok = validate_audience(Action, Actor, Scope, Audience),
    %% C2C rechecks original staging/formal identity when its PG checkpoint
    %% preceded a crash before the source Ra checkpoint. Allow that replay
    %% to finish before removing the last possible original delivery row.
    ok = msg_journal_projector:require_source_checkpoint(Consumer, Source, SourceSeq),
    ConvSeq = msg_s2c_delete_repo:source_ready_tx(
        Conn, Consumer, Source, SourceSeq, Epoch, Scope, Target
    ),
    ok = msg_s2c_delete_repo:apply_tx(Conn, Source, ConvSeq, Action, Target, Actor, Scope, Id),
    Base = payload(Action, Target, Scope),
    Payload =
        case Action of
            <<"C2C_DEL_EVERYONE">> ->
                Base;
            _ ->
                Base#{
                    <<"s2c_epoch">> => integer_to_binary(Epoch),
                    <<"s2c_source_index">> => integer_to_binary(Index),
                    <<"s2c_tenant">> => Tenant
                }
        end,
    Intervals = elib_retry_config:intervals(<<"s2c">>),
    case msg_s2c_ds:send_tx(Conn, Actor, Audience, Action, Payload, Id, Intervals) of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {delete_notice_stage, Reason}})
    end.

validate_audience(<<"C2C_DEL_EVERYONE">>, Actor, Peer, Members) when
    is_integer(Actor), Actor > 0, is_integer(Peer), Peer > 0, Actor =/= Peer
->
    case Members =:= lists:sort([Actor, Peer]) of
        true -> ok;
        false -> elib_pg:abort({rollback, invalid_delete_recipients})
    end;
validate_audience(<<"C2G_DEL_FOR_ME">>, Actor, _Gid, [Actor]) ->
    ok;
validate_audience(<<"C2G_DEL_EVERYONE">>, Actor, _Gid, Members) when is_list(Members) ->
    case
        lists:usort(Members) =:= Members andalso lists:member(Actor, Members) andalso
            lists:all(fun(U) -> is_integer(U) andalso U > 0 end, Members)
    of
        true -> ok;
        false -> elib_pg:abort({rollback, invalid_delete_recipients})
    end;
validate_audience(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_delete_recipients}).

payload(<<"C2C_DEL_EVERYONE">>, Target, Peer) ->
    #{<<"old_msg_id">> => Target, <<"peer_id">> => integer_to_binary(Peer)};
payload(Action, Target, Gid) when
    Action =:= <<"C2G_DEL_EVERYONE">>; Action =:= <<"C2G_DEL_FOR_ME">>
->
    Bin = integer_to_binary(Gid),
    #{<<"old_msg_id">> => Target, <<"gid">> => Bin, <<"to">> => Bin}.
