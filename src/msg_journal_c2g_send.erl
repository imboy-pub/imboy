-module(msg_journal_c2g_send).
-moduledoc "Route plain group text through the explicitly activated Journal cutover.".

-export([route/5]).

-spec route(binary(), pos_integer(), binary(), integer(), map()) ->
    pg_owned | ok | {reply, map()}.
route(Id, Uid, To, Group, Data) ->
    Restricted = maps:get(journal_only, Data, false),
    Enabled =
        application:get_env(imboy, journal_c2g_enabled, false) =:= true andalso
            msg_journal_writer:enabled(),
    case {Enabled, Restricted} of
        {false, false} ->
            pg_owned;
        {false, true} ->
            unavailable(Id, To);
        {true, _} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            Partition = msg_archive_repo:conv_key(<<"c2g">>, Uid, Group),
            case imboy_journal:partition_cutover(Partition, Timeout) of
                {ok, {ok, unowned}, _} when not Restricted -> pg_owned;
                {ok, {ok, #{cutover_epoch := Epoch} = Mapping}, _} ->
                    append(Id, Uid, To, Group, Data, Mapping, Epoch, Timeout);
                _ ->
                    unavailable(Id, To)
            end
    end.

append(Id, Uid, To, Group, Data, Mapping, Epoch, Timeout) ->
    Auth = maps:get(journal_auth_context, Data, #{}),
    case {plain_text(Group, Data), msg_journal_ws_session:group_text_proof(Auth)} of
        {{ok, Text, Created}, {ok, #{actor := Uid, device := Device} = Proof}} ->
            Body = #{
                group_id => Group,
                from_id => Uid,
                sender_did => Device,
                msg_id => Id,
                text => Text,
                created_at => Created
            },
            case msg_journal_writer:append_group_text(Body, Mapping, Proof, Timeout) of
                {ok, Kind, Seq, #{event_id := EventId}} ->
                    Ack = message_policy:build_server_ack(Id, elib_dt:millisecond()),
                    self() !
                        {journal_commit_ack, Ack#{
                            <<"type">> => <<"C2G_SERVER_ACK">>, <<"conv_seq">> => Seq
                        }},
                    notify(Kind, Group, Epoch, EventId, Timeout);
                {error, _} ->
                    unavailable(Id, To)
            end;
        _ ->
            unavailable(Id, To)
    end.

plain_text(
    Group,
    #{
        <<"msg_type">> := <<"text">>,
        <<"payload">> := Payload,
        <<"created_at">> := Created
    } = Data
) when is_map(Payload) ->
    Body = maps:without([<<"peer_id">>, <<"sender_did">>, <<"sender_dtype">>], Payload),
    Peer = maps:get(<<"peer_id">>, Payload, Group),
    Text =
        case Body of
            #{<<"content">> := Value} when map_size(Body) =:= 1 -> Value;
            #{<<"text">> := Value} when map_size(Body) =:= 1 -> Value;
            _ -> undefined
        end,
    case
        is_binary(Text) andalso byte_size(Text) > 0 andalso
            (Peer =:= Group orelse Peer =:= integer_to_binary(Group)) andalso
            maps:get(<<"action">>, Data, <<>>) =:= <<>> andalso
            maps:get(<<"e2ee">>, Data, null) =:= null andalso
            maps:get(<<"expire_secs">>, Data, undefined) =:= undefined andalso
            maps:get(<<"reply_to">>, Data, undefined) =:= undefined andalso
            not maps:is_key(<<"reply_to_msg_id">>, Data)
    of
        true ->
            case message_policy:validate_text_size(<<"text">>, <<>>, Data, false) of
                ok -> {ok, Text, created_ms(Created)};
                _ -> unsupported
            end;
        false ->
            unsupported
    end;
plain_text(_, _) ->
    unsupported.

created_ms(Created) when is_integer(Created) -> Created;
created_ms(Created) -> elib_dt:rfc3339_to(Created, millisecond).

notify(duplicate, _, _, _, _) ->
    ok;
notify(new, Group, Epoch, EventId, Timeout) ->
    _ = elib_async:async(fun() ->
        case imboy_journal:get_event(EventId, Timeout) of
            {ok, {ok, #{recipient_uids := Recipients} = Event}, _} ->
                lists:foreach(
                    fun(Uid) ->
                        lists:foreach(
                            fun({Pid, _}) -> Pid ! {journal_c2g_delivery, Group, Epoch, Event} end,
                            imboy_syn:list_by_uid(Uid)
                        )
                    end,
                    Recipients
                );
            _ ->
                ok
        end
    end),
    ok.

unavailable(Id, To) ->
    {reply, message_ds:assemble_s2c(Id, <<"service_unavailable">>, To)}.
