-module(msg_journal_enterprise_read_stage).
-moduledoc "Stage enterprise read webhooks inside the Journal projection transaction.".
-export([stage_read_tx/5, stage_read_tx/6, stage_group_read_tx/6, emit_read_target_tx/3]).

%% WAL projection already holds the transaction. Keep the webhook outbox
%% insert under the same checkpoint and use a stable ID for retry.
-spec stage_read_tx(pid(), binary(), [binary()], integer(), integer()) -> ok | {error, term()}.
stage_read_tx(Conn, WalId, Targets, Sender, Reader) ->
    stage_read_tx(Conn, WalId, Targets, Sender, Reader, fun(_) -> pending end).

-spec stage_read_tx(pid(), binary(), [binary()], integer(), integer(), fun(
    (binary()) -> drained | pending
)) ->
    ok | {error, term()}.
stage_read_tx(_Conn, _WalId, [], _Sender, _Reader, _Disposition) ->
    ok;
stage_read_tx(Conn, WalId, [MsgId | Rest], Sender, Reader, Disposition) ->
    EventId = read_outbox_id(WalId, MsgId),
    Lookup = fun() ->
        enterprise_message_origin_repo:find_direct_read_origin_tx(Conn, MsgId, Sender, Reader)
    end,
    Origin =
        case Lookup() of
            {error, read_target_not_projected} ->
                case Disposition(MsgId) of
                    drained ->
                        %% A target could have landed between the first lookup and
                        %% the checkpoint read. Classify it again after that proof.
                        case Lookup() of
                            {error, read_target_not_projected} -> {error, not_found};
                            Current -> Current
                        end;
                    pending ->
                        {error, read_target_not_projected}
                end;
            Current ->
                Current
        end,
    case emit_read_target_tx(Conn, Origin, #{event_id => EventId}) of
        ok -> stage_read_tx(Conn, WalId, Rest, Sender, Reader, Disposition);
        Error -> Error
    end.

%% Stage the exact targets authorized by Journal, in the checkpoint transaction.
-spec stage_group_read_tx(pid(), binary(), [binary()], integer(), integer(), pos_integer()) ->
    ok | {error, term()}.
stage_group_read_tx(_Conn, _WalId, [], _Group, _Reader, _Seq) ->
    ok;
stage_group_read_tx(Conn, WalId, [MsgId | Rest], Group, Reader, Seq) ->
    Target = enterprise_message_origin_repo:find_group_read_target_tx(
        Conn, MsgId, Group, Reader, Seq
    ),
    case emit_read_target_tx(Conn, Target, #{event_id => read_outbox_id(WalId, MsgId)}) of
        ok -> stage_group_read_tx(Conn, WalId, Rest, Group, Reader, Seq);
        Error -> Error
    end.

read_outbox_id(WalId, MsgId) ->
    <<Digest:16/binary, _/binary>> = crypto:hash(
        sha256, term_to_binary({WalId, MsgId}, [deterministic])
    ),
    <<"evt-rd-", (binary:encode_hex(Digest))/binary>>.

-spec emit_read_target_tx(pid(), term(), map()) -> ok | {error, term()}.
emit_read_target_tx(Conn, OriginResult, Extra) ->
    case OriginResult of
        {ok, Origin} ->
            case enterprise_webhook_logic:origin_ctx(Conn, Origin) of
                {ok, Ctx} ->
                    Resource = Extra#{
                        resource_type => enterprise_webhook_logic:origin_resource_type(Origin),
                        resource_id => maps:get(<<"msg_row_id">>, Origin)
                    },
                    case
                        enterprise_webhook_logic:emit_event_tx(
                            Conn, Ctx, <<"message.enterprise.read">>, Resource
                        )
                    of
                        {ok, _} -> ok;
                        {error, _} = Error -> Error
                    end;
                error ->
                    ok
            end;
        {error, not_found} ->
            ok;
        {error, _} = Error ->
            Error
    end.
