-module(msg_journal_c2g_send).
-moduledoc "Route plain group text through the explicitly activated Journal cutover.".

-export([route/5]).

-ifdef(TEST).
%% PG30-ACTIONS-24H T-D：quote/burn 白名单扩展 EUnit 直测入口
-export([plain_text/2]).
-endif.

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
        {{ok, Text, Created, Extra}, {ok, #{actor := Uid, device := Device} = Proof}} ->
            Body = merge_group_text_body(
                #{
                    group_id => Group,
                    from_id => Uid,
                    sender_did => Device,
                    msg_id => Id,
                    text => Text,
                    created_at => Created
                },
                Extra
            ),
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

%% PG30 quote/burn 白名单扩展：把校验后的 reply_to / expire_secs 附加进
%% WAL body（可选键；无则与既有 body 逐位一致）。
merge_group_text_body(Body, Extra) when is_map(Extra) ->
    maps:merge(Body, Extra);
merge_group_text_body(Body, _) ->
    Body.

%% PG30 quote/burn 白名单扩展：群文本受理在纯文本之上放行两个可选元数据键——
%%  * 顶层 expire_secs（阅后即焚时长，须在 msg_burn_logic 白名单内）；
%%  * 顶层 reply_to（引用回复，map 形态，msg_id 必填 1..50 字节）。
%% payload 内的 burn/quote 回声键（客户端 metadata 形态）剥离不透传；
%% 引用摘要由投影端 reply_to_msg_id/reply_to_from_id 列承载，snippet 置空
%% （journal 受理不查 PG，读取面配对约束兜底）。
plain_text(
    Group,
    #{
        <<"msg_type">> := <<"text">>,
        <<"payload">> := Payload,
        <<"created_at">> := Created
    } = Data
) when is_map(Payload) ->
    Body = maps:without(group_payload_echo_keys(), Payload),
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
            not maps:is_key(<<"reply_to_msg_id">>, Data)
    of
        true ->
            case message_policy:validate_text_size(<<"text">>, <<>>, Data, false) of
                ok ->
                    case group_text_extra(Data) of
                        unsupported -> unsupported;
                        Extra -> {ok, Text, created_ms(Created), Extra}
                    end;
                _ ->
                    unsupported
            end;
        false ->
            unsupported
    end;
plain_text(_, _) ->
    unsupported.

group_payload_echo_keys() ->
    [
        <<"peer_id">>,
        <<"sender_did">>,
        <<"sender_dtype">>,
        <<"burn">>,
        <<"burn_after_ms">>,
        <<"expire_secs">>,
        <<"reply_to">>
    ].

%% 顶层可选元数据校验：expire_secs 须在自毁秒数白名单内；reply_to 须为
%% map 形态且 msg_id 为 1..50 字节 binary（与 c2c reply_reference 同形门）。
%% 非法形态直接 unsupported（fail-closed），不降级丢键。
group_text_extra(Data) ->
    case valid_burn_extra(maps:get(<<"expire_secs">>, Data, undefined)) of
        unsupported ->
            unsupported;
        ExpireExtra ->
            case reply_extra(maps:get(<<"reply_to">>, Data, undefined)) of
                unsupported ->
                    unsupported;
                ReplyExtra ->
                    maps:merge(ExpireExtra, ReplyExtra)
            end
    end.

valid_burn_extra(undefined) ->
    #{};
%% 0 与 undefined 同义（不自毁），与 legacy c2g/c2c 语义一致。
valid_burn_extra(0) ->
    #{};
valid_burn_extra(Secs) when is_integer(Secs), Secs > 0 ->
    case msg_burn_logic:valid_expire_secs(Secs) of
        true -> #{expire_secs => Secs};
        false -> unsupported
    end;
valid_burn_extra(_) ->
    unsupported.

reply_extra(undefined) ->
    #{};
reply_extra(ReplyTo) ->
    case group_reply_reference(ReplyTo) of
        {ok, Reply} -> #{reply_to => Reply};
        invalid -> unsupported
    end.

%% 引用形态：msg_id 必填（1..50 字节 binary）；from_id 可选非负整数，
%% 缺省 0（客户端未带时与 legacy extract_reply_info 的兜底一致）；
%% 形态非法 → invalid（fail-closed，不静默纠正）。
group_reply_reference(#{<<"msg_id">> := Id} = ReplyTo) when
    is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 50
->
    case maps:get(<<"from_id">>, ReplyTo, 0) of
        FromId when is_integer(FromId), FromId >= 0 ->
            {ok, #{msg_id => Id, from_id => FromId}};
        _ ->
            invalid
    end;
group_reply_reference(_) ->
    invalid.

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
