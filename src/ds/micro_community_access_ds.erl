-module(micro_community_access_ds).
-export([
    eligible/2,
    eligible_tx/3,
    delivery_allowed/2,
    delivery_allowed_strict/2,
    revoke_channel_tx/3,
    join/2,
    group_detail_allowed/2
]).

join(Uid, Cid) ->
    try
        elib_pg:with_tx(fun(Conn) ->
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {channel, Cid})
            ),
            case micro_community_access_repo:lock_channel_tx(Conn, Cid) of
                Gid when is_integer(Gid), Gid > 0 ->
                    {ok, _} = micro_community_binding_repo:read_tx(Conn, Uid, Cid),
                    join_discussion_tx(Conn, Uid, Gid);
                _ ->
                    throw({abort_tx, discussion_access_denied})
            end
        end)
    of
        {ok, _} = Success ->
            Success;
        {channel_admission, Intent} ->
            {error, _} = group_journal_rejoin_logic:submit_channel_admission(Intent),
            {error, {503, <<"讨论服务暂不可用，请重试"/utf8>>}};
        {channel_rejoin, Gid, Key} ->
            case group_journal_rejoin_logic:submit(Key, Uid) of
                {ok, _, _} -> {ok, #{discussion_group_id => Gid}};
                {error, _} -> {error, {503, <<"讨论服务暂不可用"/utf8>>}}
            end;
        _ ->
            {error, {403, <<"讨论区不可加入"/utf8>>}}
    catch
        _:_ -> {error, {503, <<"讨论服务暂不可用"/utf8>>}}
    end.

join_discussion_tx(Conn, Uid, Gid) ->
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    Sql =
        <<"SELECT c.cutover_epoch,g.member_max FROM public.\"group\" g ",
            "JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id WHERE g.id=$1">>,
    case elib_pg:query(Conn, Sql, [Gid]) of
        {ok, [#{<<"cutover_epoch">> := Epoch, <<"member_max">> := Capacity}]} ->
            case group_journal_rejoin_logic:stage_channel_tx(Conn, Gid, Epoch, Uid, Capacity) of
                {ok, Key} -> {channel_rejoin, Gid, Key};
                {channel_admission, _} = Intent -> Intent;
                already_member -> {ok, #{discussion_group_id => Gid}};
                {error, Reason} -> throw({abort_tx, Reason})
            end;
        {ok, []} ->
            case
                group_member_ds:join_group(Conn, <<"channel_discussion">>, Uid, Gid, #{role => 1})
            of
                {ok, _} -> {ok, #{discussion_group_id => Gid}};
                {error, JoinError} -> elib_pg:abort({abort_tx, JoinError})
            end;
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

eligible(Gid, Uid) ->
    try
        micro_community_access_repo:eligible(Gid, Uid)
    catch
        _:_ -> false
    end.

eligible_tx(Conn, Gid, Uid) ->
    micro_community_access_repo:eligible_tx(Conn, Gid, Uid).

%% Called at the actual websocket delivery boundary, including fired retries.
delivery_allowed(Uid, Data) when is_binary(Data) ->
    case decode_delivery_binary(Data) of
        {ok, Decoded} -> delivery_allowed(Uid, Decoded);
        error -> false
    end;
delivery_allowed(Uid, #{<<"type">> := <<"C2G">>} = Msg) ->
    Gid = maps:get(<<"to">>, Msg, maps:get(<<"to_id">>, Msg, 0)),
    legacy_delivery_result(group_delivery_allowed_strict(Gid, Uid));
delivery_allowed(Uid, #{<<"type">> := <<"S2C">>} = Msg) ->
    legacy_delivery_result(delivery_allowed_strict(Uid, Msg));
delivery_allowed(Uid, Messages) when is_list(Messages) ->
    case normalize_delivery_object(Messages) of
        {ok, Map} when Messages =/= [] -> delivery_allowed(Uid, Map);
        _ -> lists:all(fun(Msg) -> delivery_allowed(Uid, Msg) end, Messages)
    end;
delivery_allowed(_Uid, Msg) when is_map(Msg) -> true;
delivery_allowed(_, _) ->
    false.

%% @doc delivery_allowed/2 的严格变体：{ok, boolean()} | {error, Reason}。
%% 与折叠版的语义差异仅在「无法判定」——存储查询失败/求值异常上抛 {error, ...}，
%% 供投递侧区分「确定性拒绝」（可安全做按设备 ACK 等不可逆动作）与「存疑」
%% （fail-closed 不下发、但不做不可逆动作，留待下次重判）。畸形 payload
%% （normalize 失败）仍视为确定性拒绝 {ok, false}，与折叠版一致。
-spec delivery_allowed_strict(integer() | binary(), map() | binary()) ->
    {ok, boolean()} | {error, term()}.
delivery_allowed_strict(Uid, Data) when is_binary(Data) ->
    %% 严格路径只接受 object 信封；数组/标量无法判定通道，按「存疑」上抛。
    case decode_delivery_binary(Data) of
        {ok, M} when is_map(M) -> delivery_allowed_strict(Uid, M);
        _ -> {error, {delivery_predicate_exception, decode_failed}}
    end;
delivery_allowed_strict(Uid, #{<<"type">> := <<"C2G">>} = Msg) ->
    Gid = maps:get(<<"to">>, Msg, maps:get(<<"to_id">>, Msg, 0)),
    group_delivery_allowed_strict(Gid, Uid);
%% Accept only an identity-only WAL refresh addressed to this recipient.
delivery_allowed_strict(Uid, #{
    <<"type">> := <<"S2C">>,
    <<"action">> := <<"group_notice_published">>,
    <<"id">> := <<"s2cnotice:", _/binary>>,
    <<"to">> := To,
    <<"payload">> := #{<<"notice_ra_scope">> := _} = Payload
}) when
    map_size(Payload) =:= 7
->
    Reader = elib_cnv:safe_to_integer(Uid),
    case Reader > 0 andalso Reader =:= elib_cnv:safe_to_integer(To) of
        true ->
            case msg_journal_s2c_notice:personal_notice_refresh(Payload, Reader) of
                {ok, false} -> {ok, false};
                {ok, Payload} -> {ok, true};
                {error, _} = Error -> Error
            end;
        false ->
            {ok, false}
    end;
%% The WAL sender emits a stripped refresh frame only after checking Ra.
%% Recheck the recipient and Ra epoch without accepting arbitrary extra data.
delivery_allowed_strict(Uid, #{
    <<"type">> := <<"S2C">>,
    <<"action">> := <<"group_notice_published">>,
    <<"id">> := <<"s2cnotice:", _/binary>>,
    <<"to">> := To,
    <<"payload">> := #{
        <<"gid">> := Group,
        <<"notice_personal_epoch">> := Epoch,
        <<"notice_member_generation">> := 1,
        <<"notice_id">> := _,
        <<"publisher_id">> := _
    } = Payload
}) when
    is_integer(Group), Group > 0, is_integer(Epoch), Epoch > 0, map_size(Payload) =:= 5
->
    Reader = elib_cnv:safe_to_integer(Uid),
    case Reader > 0 andalso Reader =:= elib_cnv:safe_to_integer(To) of
        true ->
            case msg_journal_c2g_cutover_repo:current_member(Group, Reader, Epoch) of
                ok -> {ok, true};
                {error, denied} -> {ok, false};
                {error, _} = Error -> Error
            end;
        false ->
            {ok, false}
    end;
delivery_allowed_strict(
    Uid, #{<<"type">> := <<"S2C">>, <<"action">> := <<"group_notice_published">>} = Msg
) ->
    case normalize_delivery_object(maps:get(<<"payload">>, Msg, undefined)) of
        {ok, Payload} ->
            Gid = maps:get(<<"gid">>, Payload, maps:get(<<"group_id">>, Payload, 0)),
            case maps:find(<<"notice_member_generation">>, Payload) of
                error -> group_notice_delivery_allowed(Gid, Uid);
                {ok, Generation} -> group_notice_delivery_allowed(Gid, Uid, Generation)
            end;
        error ->
            {ok, false}
    end;
delivery_allowed_strict(Uid, #{<<"type">> := <<"S2C">>, <<"action">> := Action} = Msg) when
    Action =:= <<"C2G_DEL_EVERYONE">>; Action =:= <<"C2G_DEL_FOR_ME">>
->
    case normalize_delivery_object(maps:get(<<"payload">>, Msg, undefined)) of
        {ok, #{
            <<"gid">> := G,
            <<"s2c_source_index">> := I,
            <<"s2c_epoch">> := E,
            <<"s2c_tenant">> := Tenant
        }} ->
            To = maps:get(<<"to">>, Msg, maps:get(<<"to_id">>, Msg, undefined)),
            From = maps:get(<<"from">>, Msg, maps:get(<<"from_id">>, Msg, undefined)),
            Reader = elib_cnv:safe_to_integer(Uid),
            case
                Reader > 0 andalso elib_cnv:safe_to_integer(To) =:= Reader andalso
                    (Action =/= <<"C2G_DEL_FOR_ME">> orelse
                        elib_cnv:safe_to_integer(From) =:= Reader)
            of
                true -> delete_recipient_status(Reader, Tenant, G, E, I);
                false -> {ok, false}
            end;
        {ok, Legacy} ->
            %% Historical rows (and immediate actor replies) have no WAL coordinate.
            Reader = elib_cnv:safe_to_integer(Uid),
            From = elib_cnv:safe_to_integer(maps:get(<<"from">>, Msg, 0)),
            ActorReply = Reader > 0 andalso From =:= Reader,
            %% Only the actor reply addressed its group in the outer "to".
            %% In a peer notice that field is a user ID and may collide with a group.
            ReplyGroup =
                case ActorReply of
                    true -> maps:get(<<"to">>, Msg, 0);
                    false -> 0
                end,
            Gid = maps:get(<<"gid">>, Legacy, maps:get(<<"to">>, Legacy, ReplyGroup)),
            case Action =/= <<"C2G_DEL_FOR_ME">> orelse ActorReply of
                true -> group_notice_delivery_allowed(Gid, Reader);
                false -> {ok, false}
            end;
        error ->
            {ok, false}
    end;
%% The WAL delivery worker has already bound the terminal notification to its
%% recipient and checked the deletion fence. The old channel no longer grants access.
delivery_allowed_strict(Uid, #{
    <<"type">> := <<"S2C">>,
    <<"action">> := <<"channel_deleted">>,
    <<"id">> := <<"s2cnotice:", _/binary>>,
    <<"to">> := To,
    <<"payload">> := #{<<"channel_id">> := _} = Payload
}) when map_size(Payload) =:= 1 ->
    {ok,
        elib_cnv:safe_to_integer(Uid) > 0 andalso
            elib_cnv:safe_to_integer(Uid) =:= elib_cnv:safe_to_integer(To)};
delivery_allowed_strict(Uid, #{
    <<"type">> := <<"S2C">>,
    <<"action">> := <<"group_dissolve">>,
    <<"id">> := <<"s2cnotice:", _/binary>>,
    <<"to">> := To,
    <<"payload">> := Payload
}) ->
    Reader = elib_cnv:safe_to_integer(Uid),
    case Reader > 0 andalso Reader =:= elib_cnv:safe_to_integer(To) of
        true -> msg_journal_s2c_notice:delivery_allowed(<<"group_dissolve">>, Payload, Reader);
        false -> {ok, false}
    end;
delivery_allowed_strict(Uid, #{<<"type">> := <<"S2C">>} = Msg) ->
    case normalize_delivery_object(maps:get(<<"payload">>, Msg, undefined)) of
        {ok, Payload} ->
            case maps:get(<<"gid">>, Payload, maps:get(<<"group_id">>, Payload, undefined)) of
                undefined ->
                    channel_delivery_allowed_strict(Uid, Payload);
                Gid ->
                    s2c_group_delivery_allowed(Gid, Uid, Msg, Payload)
            end;
        error ->
            {ok, false}
    end;
delivery_allowed_strict(_Uid, Msg) when is_map(Msg) ->
    {ok, true}.

delete_recipient_status(Uid, Tenant, Group, Epoch, Index) ->
    Gid = elib_cnv:safe_to_integer(Group),
    try
        msg_journal_route:request(s2c_group_recipient_status, [
            Gid,
            Tenant,
            elib_cnv:safe_to_integer(Epoch),
            elib_cnv:safe_to_integer(Index),
            Uid,
            msg_journal_projector:timeout_ms()
        ])
    of
        {ok, {ok, true}, _} -> msg_s2c_delete_repo:recipient_allowed(Gid, Uid);
        {ok, {ok, false}, _} -> {ok, false};
        Other -> {error, {delete_recipient_authority, Other}}
    catch
        Class:Reason -> {error, {delete_recipient_authority, Class, Reason}}
    end.

%% @private Decode once for both the legacy boolean and strict tri-state APIs.
decode_delivery_binary(Data) ->
    try
        {ok, jsone:decode(Data, [{object_format, map}])}
    catch
        _:_ -> error
    end.

%% Legacy delivery remains fail-closed: an authority error is represented as false.
legacy_delivery_result({ok, Allowed}) ->
    Allowed;
legacy_delivery_result({error, _Reason}) ->
    false.

%% Announcements carry group content, including when replayed from offline storage.
group_notice_delivery_allowed(Gid, Uid) ->
    group_notice_delivery_allowed(Gid, Uid, any).

group_notice_delivery_allowed(Gid0, Uid0, Generation) ->
    Gid = elib_cnv:safe_to_integer(Gid0),
    Uid = elib_cnv:safe_to_integer(Uid0),
    case Gid > 0 andalso Uid > 0 of
        false ->
            {ok, false};
        true ->
            try group_history_access_repo:authorize_strict(Uid, Gid) of
                {ok, _} when Generation =:= any -> {ok, true};
                {ok, #{generation_no := Current}} ->
                    {ok,
                        is_integer(Generation) andalso Generation > 0 andalso
                            Current =:= Generation};
                {error, denied} ->
                    {ok, false};
                {error, _} = Error ->
                    Error
            catch
                _:Reason -> {error, {delivery_predicate_exception, Reason}}
            end
    end.

s2c_group_delivery_allowed(Gid, Uid, Msg, Payload) ->
    case group_delivery_allowed_strict(Gid, Uid) of
        {ok, false} -> journal_self_leave_notice(Gid, Uid, Msg, Payload);
        Result -> Result
    end.

journal_self_leave_notice(
    Gid0,
    Uid0,
    #{
        <<"action">> := <<"group_member_leave">>, <<"id">> := Id
    } = Msg,
    #{<<"leave_uid">> := Leaver}
) when is_binary(Id) ->
    try
        Gid = ec_cnv:to_integer(Gid0),
        Uid = ec_cnv:to_integer(Uid0),
        From = maps:get(<<"from">>, Msg, maps:get(<<"from_id">>, Msg, 0)),
        To = maps:get(<<"to">>, Msg, maps:get(<<"to_id">>, Msg, 0)),
        case
            Uid > 0 andalso Gid > 0 andalso Uid =:= ec_cnv:to_integer(Leaver) andalso
                Uid =:= ec_cnv:to_integer(From) andalso Uid =:= ec_cnv:to_integer(To)
        of
            true -> committed_leave_notice(Gid, Uid, Id);
            false -> {ok, false}
        end
    catch
        _:Reason -> {error, {delivery_predicate_exception, Reason}}
    end;
journal_self_leave_notice(_, _, _, _) ->
    {ok, false}.

committed_leave_notice(Gid, Uid, Id) ->
    case msg_journal_c2g_cutover_repo:leave_notice_versions(Gid, Uid) of
        {ok, Versions} ->
            {ok,
                lists:any(
                    fun(#{<<"cutover_epoch">> := Epoch, <<"member_version">> := Version}) ->
                        Key = msg_journal_c2g_cutover_repo:leave_notice_key(
                            Gid, Epoch, Uid, Version
                        ),
                        Id =:= msg_s2c_ds:deterministic_msg_id(Key, Uid)
                    end,
                    Versions
                )};
        {error, _} = Error ->
            Error
    end.

group_delivery_allowed_strict(Gid, Uid) ->
    try
        micro_community_access_repo:delivery_allowed_strict(
            ec_cnv:to_integer(Gid), ec_cnv:to_integer(Uid)
        )
    catch
        _:Reason -> {error, {delivery_predicate_exception, Reason}}
    end.

channel_delivery_allowed_strict(Uid, Payload) ->
    case maps:get(<<"channel_id">>, Payload, undefined) of
        undefined ->
            {ok, true};
        ChannelId ->
            try
                organization_resource_access_repo:channel_allowed_strict(
                    ec_cnv:to_integer(ChannelId), ec_cnv:to_integer(Uid)
                )
            catch
                _:Reason -> {error, {delivery_predicate_exception, Reason}}
            end
    end.

%% Binary-key objects only; duplicate keys cannot override a group id/type.
normalize_delivery_object(Map) when is_map(Map) ->
    case lists:all(fun is_binary/1, maps:keys(Map)) of
        true -> {ok, Map};
        false -> error
    end;
normalize_delivery_object(Pairs) when is_list(Pairs) ->
    case
        lists:all(
            fun
                ({Key, _}) when is_binary(Key) -> true;
                (_) -> false
            end,
            Pairs
        )
    of
        true ->
            Map = maps:from_list(Pairs),
            case map_size(Map) =:= length(Pairs) of
                true -> {ok, Map};
                false -> error
            end;
        false ->
            error
    end;
normalize_delivery_object(_) ->
    error.

%% Caller must execute before changing the subscription, and retain the same
%% transaction through closing the history generation and member deactivation.
revoke_channel_tx(Conn, Cid, Uid) ->
    case micro_community_access_repo:lock_channel_tx(Conn, Cid) of
        null ->
            ok;
        Gid ->
            case micro_community_access_repo:eligible_tx(Conn, Gid, Uid) of
                true ->
                    ok;
                false ->
                    ok = group_member_ds:close_history_generation(
                        Conn, Gid, Uid, <<"channel_entitlement_revoked">>
                    ),
                    micro_community_access_repo:deactivate_tx(Conn, Gid, Uid)
            end
    end.

%% Repo preserves unbound behavior; bound groups require entitlement and membership.
group_detail_allowed(Gid, Uid) ->
    try micro_community_access_repo:delivery_allowed(Gid, Uid) of
        true -> true;
        _ -> false
    catch
        _:_ -> false
    end.
