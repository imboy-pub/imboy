%%% @doc CS-BE-01B：坐席发送面协议补全验收套件（真 HTTP + 真 facade + 真 scratch PG）。
%%%
%%% 冻结契约（Web Seat 复用 widget 同款协议，经企业租户面一条路径发送）：
%%%
%%%   * `append_message`（POST conversations/:id/messages）：`asset_ids` =
%%%     TSID string 数组（list 传输形态）；空正文 + 有效 asset_ids 合法；
%%%     body 与 asset_ids **皆空 = 422 invalid_body**（确定错误码）；
%%%     同一 client_msg_id + 同一 asset_ids 重放幂等（replayed=true，同 message）；
%%%     响应含 CS-BE-01 的 assets 回显投影（五键白名单）。
%%%   * `presign`（POST /assets/presign）：C10（9f18d2b93）后**仅 POST 签发**，
%%%     视图恒无 url 键（adapter=private_object_store / rule=
%%%     opaque_token_no_url_no_object_key）；字节写入走私有对象存储适配器
%%%     （`eb_asset_app:put_object`，凭证复核：过期/篡改/同上传人/经办
%%%     ACL/hash/size/mime 全在 application 层），本套件零复制断言。
%%%   * `confirm`（POST /assets/confirm {upload_ref}）：绑定资产（active）。
%%%   * 跨租户：凭证 AAD 绑定 (Org, Workspace)——跨 Org / 跨 Workspace 的
%%%     字节写入一律 invalid_upload_ref（不进解密路径，无枚举面）。
%%%   * presign 路径 PUT 已随 C10 退役：一律 405（防字节通道回归）。
%%%
%%% 装配口径：`probe`（真事实 + 补 asset.write/conversation.write 权限，缺口
%%% 说明见 eb09_facts_probe）；密钥走 env keyring（F6 生产装配路径）。
-module(eb_seat_send_protocol_tests).

-include_lib("eunit/include/eunit.hrl").

-define(S, eb_handler_test_support).
-define(FIX, eb_pg_test_fixture).
-define(TIMEOUT_S, 60).

seat_send_protocol_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun cases/1}.

setup() ->
    %% Boot may load application env; sealed-body uploads use isolated Garage.
    Result = setup_db(),
    case Result of
        {ok, _} ->
            Previous = application:get_env(imboy, eb_asset_object_store),
            ok = application:unset_env(imboy, eb_asset_object_store),
            try
                Registry = ?FIX:install_asset_registry(),
                try
                    Garage = eb_asset_tests:garage_begin(),
                    {asset_garage, Previous, Registry, Garage, Result}
                catch
                    Class1:Reason1:Stack1 ->
                        ?FIX:restore_asset_registry(Registry),
                        erlang:raise(Class1, Reason1, Stack1)
                end
            catch
                Class:Reason:Stack ->
                    try
                        cleanup(Result)
                    after
                        ?FIX:restore_asset_store(Previous)
                    end,
                    erlang:raise(Class, Reason, Stack)
            end;
        _ ->
            Result
    end.

setup_db() ->
    case eunit_runner:eunit_setup_with_db() of
        {ok, Conn} ->
            try ?FIX:ensure_purge_role() of
                ok ->
                    {ok, Conn};
                {error, Reason} ->
                    eunit_runner:eunit_cleanup_db(Conn),
                    {error, Reason}
            catch
                Class:Reason:Stack ->
                    eunit_runner:eunit_cleanup_db(Conn),
                    erlang:raise(Class, Reason, Stack)
            end;
        {error, Reason} ->
            {error, Reason}
    end.

cleanup({asset_garage, Previous, Registry, Garage, Result}) ->
    try
        cleanup(Result)
    after
        try
            eb_asset_tests:garage_end(Garage)
        after
            try
                ?FIX:restore_asset_registry(Registry)
            after
                ?FIX:restore_asset_store(Previous)
            end
        end
    end;
cleanup({ok, Conn}) ->
    eunit_runner:eunit_cleanup_db(Conn);
cleanup(Other) ->
    Other.

cases({asset_garage, _Previous, _Registry, _Garage, Result}) ->
    cases(Result);
cases({ok, _Conn}) ->
    [
        {timeout, ?TIMEOUT_S, fun full_chain_presign_put_confirm_send_assets/0},
        {timeout, ?TIMEOUT_S, fun presign_without_https_base_omits_upload_url/0},
        {timeout, ?TIMEOUT_S, fun append_message_body_and_assets_both_empty_422/0},
        {timeout, ?TIMEOUT_S, fun append_message_invalid_asset_element_400/0},
        {timeout, ?TIMEOUT_S, fun put_rejected_cross_workspace_and_cross_org/0},
        {timeout, ?TIMEOUT_S, fun presign_cross_org_conversation_404/0},
        {timeout, ?TIMEOUT_S, fun put_method_retired_405/0}
    ];
cases(Other) ->
    erlang:error({csbe01b_seat_send_db_unavailable, Other}).

%% ===================================================================
%% 1. 全链：presign → PUT 字节 → confirm → append_message(asset_ids)
%% ===================================================================

full_chain_presign_put_confirm_send_assets() ->
    eb_direct_test_support:with_direct_asset_fixture(fun direct_send/0).

direct_send() ->
    Scope = eb_asset_it_lib:new_scope(),
    ok = eb09_facts_probe:grant([<<"asset.write">>, <<"conversation.write">>]),
    ok = set_keyring(Scope),
    PreviousBase = application:get_env(imboy, base_url),
    ok = application:set_env(imboy, base_url, <<"https://synthetic-seat.invalid">>),
    try
        Actor = maps:get(actor_user_id, Scope),
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Identity = maps:get(sales_identity_id, Scope),
        Payload = <<"CSBE01B-SEND-PAYLOAD">>,
        MsgId = <<"csbe01b-send-", (integer_to_binary(?FIX:id()))/binary>>,

        Presign = presign_ok(Actor, Org, Ws, Conv, Payload, <<"seat-notes.txt">>),
        UploadRef = maps:get(<<"upload_ref">>, Presign),
        LegacyId = maps:get(<<"asset_id">>, Presign),

        %% upload 视图形状（C10 后冻结）：恒无 url 键——即使 base_url 已配置
        %% https（本用例上面已 set），也不泄漏任何存储侧引用。
        assert_upload_url_shape(Presign, Org, Ws, UploadRef),

        %% C10：presign 不再签发 API PUT 端点——字节写入走私有对象存储
        %% 适配器（application 层 put_object 直写隔离 Garage），凭证仍是
        %% 不透明 upload_ref（同上传人复核在 put_object 内）。
        {ok, PutView} = eb_asset_app:put_object(Org, #{
            workspace_id => Ws,
            conversation_id => Conv,
            upload_ref => UploadRef,
            payload => Payload,
            actor_user_id => Actor,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        }),
        ?assertEqual(pending_confirm, maps:get(status, PutView)),

        %% confirm：绑定资产 → active。
        ?assertEqual(LegacyId, to_bin(maps:get(asset_id, PutView))),
        ConfirmResp = direct_upload(Actor, Org, Ws, Conv, Payload),
        AssetIdBin = maps:get(<<"asset_id">>, ?S:payload(ConfirmResp)),
        ?assertEqual(200, maps:get(status, ConfirmResp)),
        ?assertEqual(<<"active">>, maps:get(<<"status">>, ?S:payload(ConfirmResp))),

        %% 发送附件消息：asset_ids（TSID string 数组）+ 空正文，出站坐席身份。
        SendResp = send_message(Actor, Org, Ws, Conv, MsgId, #{
            <<"body">> => <<>>,
            <<"asset_ids">> => [AssetIdBin],
            <<"identity_id">> => integer_to_binary(Identity)
        }),
        ?assertEqual(200, maps:get(status, SendResp)),
        ?assertEqual(0, ?S:code(SendResp)),
        SendView = ?S:payload(SendResp),
        ?assertEqual(true, maps:get(<<"accepted">>, SendView)),
        ?assertEqual(false, maps:get(<<"replayed">>, SendView)),
        Assets = maps:get(<<"assets">>, maps:get(<<"message">>, SendView), missing),
        %% CS-BE-01 冻结五键白名单 + 逐值核对（id 是 TSID string）。
        ?assertEqual([{AssetIdBin, <<"seat-notes.txt">>, <<"active">>}], [
            {maps:get(<<"id">>, A), maps:get(<<"file_name">>, A), maps:get(<<"status">>, A)}
         || A <- Assets
        ]),
        lists:foreach(
            fun(A) ->
                ?assertEqual(
                    [<<"file_name">>, <<"id">>, <<"mime">>, <<"size_bytes">>, <<"status">>],
                    lists:usort(maps:keys(A))
                ),
                ?assertEqual(<<"text/plain">>, maps:get(<<"mime">>, A)),
                ?assertEqual(byte_size(Payload), maps:get(<<"size_bytes">>, A))
            end,
            Assets
        ),

        %% 重放幂等：同一 client_msg_id + 同一 asset_ids → 同一 message（含 assets）。
        ReplayResp = send_message(Actor, Org, Ws, Conv, MsgId, #{
            <<"asset_ids">> => [AssetIdBin],
            <<"identity_id">> => integer_to_binary(Identity)
        }),
        ?assertEqual(200, maps:get(status, ReplayResp)),
        ReplayView = ?S:payload(ReplayResp),
        ?assertEqual(true, maps:get(<<"replayed">>, ReplayView)),
        ?assertEqual(
            maps:get(<<"message_id">>, SendView),
            maps:get(<<"message_id">>, ReplayView)
        ),
        ?assertEqual(Assets, maps:get(<<"assets">>, maps:get(<<"message">>, ReplayView)))
    after
        restore_base(PreviousBase),
        _ = application:unset_env(imboy, eb_enterprise_keyring),
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

presign_without_https_base_omits_upload_url() ->
    Scope = eb_asset_it_lib:new_scope(),
    PreviousBase = application:get_env(imboy, base_url),
    ok = eb09_facts_probe:grant([<<"asset.write">>]),
    ok = set_keyring(Scope),
    try
        Actor = maps:get(actor_user_id, Scope),
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        lists:foreach(
            fun(Base) ->
                restore_base(Base),
                Presign = presign_ok(Actor, Org, Ws, Conv, <<"synthetic">>, undefined),
                assert_upload_url_shape(Presign, Org, Ws, maps:get(<<"upload_ref">>, Presign)),
                ?assertNot(maps:is_key(<<"url">>, maps:get(<<"upload">>, Presign)))
            end,
            [undefined, {ok, <<"http://synthetic-seat.invalid">>}]
        )
    after
        restore_base(PreviousBase),
        _ = application:unset_env(imboy, eb_enterprise_keyring),
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

restore_base({ok, Value}) -> application:set_env(imboy, base_url, Value);
restore_base(undefined) -> application:unset_env(imboy, base_url).

%% ===================================================================
%% 2. body 与 asset_ids 皆空：422 invalid_body（确定错误码）
%% ===================================================================

append_message_body_and_assets_both_empty_422() ->
    Scope = eb_asset_it_lib:new_scope(),
    ok = eb09_facts_probe:grant([<<"conversation.write">>]),
    ok = set_keyring(Scope),
    try
        Actor = maps:get(actor_user_id, Scope),
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Identity = maps:get(sales_identity_id, Scope),
        Resp = send_message(
            Actor,
            Org,
            Ws,
            Conv,
            <<"csbe01b-empty-", (integer_to_binary(?FIX:id()))/binary>>,
            #{<<"identity_id">> => integer_to_binary(Identity)}
        ),
        ?assertEqual(422, maps:get(status, Resp)),
        %% 稳定标签：{invalid_body, undefined} 的原子路径（undefined 是缺省
        %% 标记，非取值泄漏——body 未提供即 undefined）。
        ?assertEqual(<<"invalid_body.undefined">>, ?S:msg(Resp)),
        Empty = send_message(Actor, Org, Ws, Conv, <<"explicit-empty">>, #{
            <<"identity_id">> => integer_to_binary(Identity),
            <<"body">> => <<>>,
            <<"asset_ids">> => []
        }),
        ?assertEqual(422, maps:get(status, Empty))
    after
        _ = application:unset_env(imboy, eb_enterprise_keyring),
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

%% ===================================================================
%% 3. asset_ids 元素非法（非 TSID）：400 invalid_param.asset_ids
%% ===================================================================

append_message_invalid_asset_element_400() ->
    Scope = eb_asset_it_lib:new_scope(),
    ok = eb09_facts_probe:grant([<<"conversation.write">>]),
    try
        Actor = maps:get(actor_user_id, Scope),
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Conv = maps:get(conversation_id, Scope),
        Identity = maps:get(sales_identity_id, Scope),
        Resp = send_message(
            Actor,
            Org,
            Ws,
            Conv,
            <<"csbe01b-badids-", (integer_to_binary(?FIX:id()))/binary>>,
            #{
                <<"body">> => <<>>,
                <<"asset_ids">> => [<<"not-a-tsid">>],
                <<"identity_id">> => integer_to_binary(Identity)
            }
        ),
        ?assertEqual(400, maps:get(status, Resp)),
        ?assertEqual(<<"invalid_param.asset_ids">>, ?S:msg(Resp))
    after
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

%% ===================================================================
%% 4. 跨租户字节写入：凭证 AAD 绑定 (Org, Workspace)——跨 Ws / 跨 Org
%%    在 eb_asset_app:put_object 复核层一律 invalid_upload_ref（C10 后
%%    API 面 PUT 已退役，租户绑定改由字节写入复核层保证）
%% ===================================================================

put_rejected_cross_workspace_and_cross_org() ->
    Scope = eb_asset_it_lib:new_scope(),
    ok = eb09_facts_probe:grant([<<"asset.write">>]),
    ok = set_keyring(Scope),
    try
        Actor = maps:get(actor_user_id, Scope),
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        OtherOrg = maps:get(other_org_id, Scope),
        OtherWs = maps:get(other_workspace_id, Scope),
        Conv = maps:get(conversation_id, Scope),
        Payload = <<"CSBE01B-CROSS">>,
        KeyRef = eb_asset_it_lib:key_ref(Scope),

        Presign = presign_ok(Actor, Org, Ws, Conv, Payload, undefined),
        UploadRef = maps:get(<<"upload_ref">>, Presign),

        %% 跨 Workspace（同 Org）：AAD 绑定 (Org, Ws) 不匹配 ⇒ 确定拒绝
        %% （不进解密路径，无枚举面；成员/职能/权限门在本 Org 侧本可通过）。
        ?assertEqual(
            {error, invalid_upload_ref},
            eb_asset_app:put_object(Org, #{
                workspace_id => OtherWs,
                conversation_id => Conv,
                upload_ref => UploadRef,
                payload => Payload,
                actor_user_id => Actor,
                key_ref => KeyRef
            })
        ),
        %% 跨 Org 重放同一凭证 ⇒ 同一确定拒绝。
        ?assertEqual(
            {error, invalid_upload_ref},
            eb_asset_app:put_object(OtherOrg, #{
                workspace_id => OtherWs,
                conversation_id => Conv,
                upload_ref => UploadRef,
                payload => Payload,
                actor_user_id => Actor,
                key_ref => KeyRef
            })
        )
    after
        _ = application:unset_env(imboy, eb_enterprise_keyring),
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

%% ===================================================================
%% 5. presign 指向跨 Org 会话：404（不区分不存在与跨租户，避免枚举）
%% ===================================================================

presign_cross_org_conversation_404() ->
    Scope = eb_asset_it_lib:new_scope(),
    ok = eb09_facts_probe:grant([<<"asset.write">>]),
    try
        Actor = maps:get(actor_user_id, Scope),
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        ForeignConv = maps:get(conversation_id, Scope) + ?FIX:id(),
        Payload = <<"CSBE01B-FOREIGN">>,
        ?S:with_listener(tenant, presign, session(probe, Actor), fun(Port) ->
            Resp = ?S:request(
                Port,
                <<"POST">>,
                qs_ws(presign_path(Org), Ws),
                #{
                    conversation_id => integer_to_binary(ForeignConv),
                    mime => <<"text/plain">>,
                    size_bytes => byte_size(Payload),
                    object_hash => eb_asset_content:sha256_hex(Payload)
                }
            ),
            ?assertEqual(404, maps:get(status, Resp)),
            ?assertEqual(<<"not_found">>, ?S:msg(Resp))
        end)
    after
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

%% ===================================================================
%% 6. C10 后：presign 路径 PUT 方法已退役——无凭证/非成员的 PUT 均 405
%%    （方法门在授权门之前，字节通道不回归；401/403 授权门负例由
%%    eb_tenant_handler_tests 的 A03 资产三面用例覆盖）
%% ===================================================================

put_method_retired_405() ->
    Scope = eb_asset_it_lib:new_scope(),
    try
        {Org, Ws} = eb_asset_it_lib:tenant(Scope),
        Resp0 = put_query(
            0,
            presign_path(Org),
            [
                {<<"workspace_id">>, Ws}, {<<"upload_ref">>, <<"forged-ref">>}
            ],
            <<"x">>
        ),
        ?assertEqual(405, maps:get(status, Resp0)),
        %% 无成员关系的真实 uid：同样 405（字节不落桶）。
        Resp1 = put_query(
            maps:get(peer_user_id, Scope),
            presign_path(Org),
            [
                {<<"workspace_id">>, Ws}, {<<"upload_ref">>, <<"forged-ref">>}
            ],
            <<"x">>
        ),
        ?assertEqual(405, maps:get(status, Resp1))
    after
        ok = eb09_facts_probe:clear(),
        ?FIX:cleanup(Scope)
    end.

%% ===================================================================
%% 内部辅助
%% ===================================================================

set_keyring(Scope) ->
    #{key := Key, key_version := V} = eb_asset_it_lib:key_ref(Scope),
    application:set_env(imboy, eb_enterprise_keyring, #{
        active_version => V,
        keys => #{V => binary:encode_hex(Key, lowercase)}
    }).

session(probe, Uid) ->
    #{current_uid => Uid, auth_facts => ?S:facts({probe, []})}.

presign_path(Org) ->
    ?S:path(tenant, presign, #{org_id => Org}).

%% presign POST（成功即返回 payload map）。
presign_ok(Actor, Org, Ws, Conv, Payload, FileName) ->
    Resp = ?S:with_listener(tenant, presign, session(probe, Actor), fun(Port) ->
        ?S:request(
            Port,
            <<"POST">>,
            qs_ws(presign_path(Org), Ws),
            presign_body(
                Conv, Payload, FileName
            )
        )
    end),
    ?assertEqual(200, maps:get(status, Resp)),
    ?S:payload(Resp).

presign_body(Conv, Payload, undefined) ->
    #{
        conversation_id => integer_to_binary(Conv),
        mime => <<"text/plain">>,
        size_bytes => byte_size(Payload),
        object_hash => eb_asset_content:sha256_hex(Payload)
    };
presign_body(Conv, Payload, FileName) ->
    (presign_body(Conv, Payload, undefined))#{file_name => FileName}.

%% PUT 原始字节：PathQuery 已是完整 path?query（服务端 URL 原样）。
put_raw(Actor, PathQuery, Payload) ->
    with_presign_listener(Actor, fun(Port) ->
        ?S:request(Port, <<"PUT">>, PathQuery, Payload, #{
            <<"content-type">> => <<"application/octet-stream">>
        })
    end).

%% PUT 原始字节：查询串由参数拼装（**百分号编码**——upload_ref 的 base64
%% 字母表含 + / =，裸拼会被 cow_qs 当 form 编码破坏）。
put_query(Actor, Path, Qs, Payload) ->
    Query = uri_string:compose_query([{K, to_bin(V)} || {K, V} <- Qs]),
    put_raw(Actor, <<Path/binary, $?, Query/binary>>, Payload).

with_presign_listener(Actor, Fun) ->
    ?S:with_listener(tenant, presign, session(probe, Actor), Fun).

%% The opaque upload_ref alone cannot supply a storage winner proof.
direct_upload(Actor, Org, Ws, Conv, Payload) ->
    Body = (presign_body(Conv, Payload, <<"seat-notes.txt">>))#{
        operation => <<"register">>, client_upload_id => elib_uuid:gen_v7()
    },
    Resp = with_presign_listener(Actor, fun(Port) ->
        ?S:request(Port, <<"POST">>, qs_ws(presign_path(Org), Ws), Body)
    end),
    ?assertEqual(200, maps:get(status, Resp)),
    #{<<"object_key">> := Key, <<"attempt_id">> := Attempt, <<"upload">> := Upload} =
        ?S:payload(Resp),
    Headers = [
        {binary_to_list(K), binary_to_list(V)}
     || {K, V} <- maps:to_list(maps:get(<<"required_headers">>, Upload))
    ],
    ok = eb_direct_test_support:direct_put(maps:get(<<"url">>, Upload), Headers, Payload),
    Confirm = #{object_key => Key, attempt_id => elib_cnv:safe_to_integer(Attempt)},
    put(eb_seat_send_proof, {Org, Ws, Conv, Key, eb_asset_content:sha256_hex(Payload)}),
    try
        ?S:with_listener(tenant, confirm_asset, session(probe, Actor), fun(Port) ->
            Path = qs_ws(?S:path(tenant, confirm_asset, #{org_id => Org}), Ws),
            confirm_upload(Port, Path, Confirm, erlang:monotonic_time(millisecond) + 25000)
        end)
    after
        erase(eb_seat_send_proof),
        erase(eb_seat_send_proof_recorded)
    end.

confirm_upload(Port, Path, Confirm, Deadline) ->
    Resp = ?S:request(Port, <<"POST">>, Path, Confirm),
    case maps:get(status, Resp) =:= 409 andalso erlang:monotonic_time(millisecond) < Deadline of
        true ->
            case get(eb_seat_send_proof_recorded) of
                true ->
                    ok;
                _ ->
                    {Org, Ws, Conv, Key, Hash} = get(eb_seat_send_proof),
                    ok = eb_direct_test_support:record_scan_proof(Org, Ws, Conv, Key, Hash),
                    put(eb_seat_send_proof_recorded, true)
            end,
            timer:sleep(150),
            confirm_upload(Port, Path, Confirm, Deadline);
        false ->
            Resp
    end.

send_message(Actor, Org, Ws, Conv, ClientMsgId, Extra) ->
    ?S:with_listener(tenant, conversation_messages, session(probe, Actor), fun(Port) ->
        ?S:request(
            Port,
            <<"POST">>,
            qs_ws(?S:path(tenant, conversation_messages, #{org_id => Org, id => Conv}), Ws),
            maps:merge(
                #{client_msg_id => ClientMsgId, sender_type => <<"business_identity">>},
                Extra
            )
        )
    end).

%% workspace_id 单参数查询串（十进制 TSID 无需编码）。
qs_ws(Path, Ws) ->
    <<Path/binary, "?workspace_id=", (integer_to_binary(Ws))/binary>>.

%% upload 视图形状断言（C10 后冻结契约）：presign 仅 POST 签发，字节写入
%% 走私有对象存储适配器——视图**恒无 url 键**（adapter/rule 显式声明）；
%% token 即 upload_ref（不透明：既非 URL 也不含对象 key / 签名参数）；
%% expires_at 短 TTL 存在（≤ now + 1h 上界）。
assert_upload_url_shape(Presign, _Org, _Ws, UploadRef) ->
    Upload = maps:get(<<"upload">>, Presign),
    ?assertEqual(<<"PUT">>, maps:get(<<"method">>, Upload)),
    ?assertEqual(UploadRef, maps:get(<<"token">>, Upload)),
    ?assertEqual(<<"private_object_store">>, maps:get(<<"adapter">>, Upload)),
    ?assertEqual(
        <<"opaque_token_no_url_no_object_key">>, maps:get(<<"rule">>, Upload)
    ),
    ?assert(not maps:is_key(<<"url">>, Upload)),
    %% 存储引用零出站：凭证不透明，既不是 URL 也不携带对象 key / 签名参数。
    ?assertEqual(nomatch, binary:match(UploadRef, <<"://">>)),
    ?assertEqual(nomatch, binary:match(UploadRef, <<"object_key">>)),
    ?assertEqual(nomatch, binary:match(UploadRef, <<"X-Amz-">>)),
    ExpiresAt = maps:get(<<"expires_at">>, Upload, undefined),
    ?assert(is_integer(ExpiresAt)),
    ?assert(ExpiresAt =< eb_asset_it_lib:now_sec() + 3600).

to_bin(V) when is_binary(V) -> V;
to_bin(V) when is_integer(V) -> integer_to_binary(V).
