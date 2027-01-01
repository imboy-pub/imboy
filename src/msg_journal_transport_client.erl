-module(msg_journal_transport_client).
-moduledoc """
独立 Journal 窄传输客户端（ADR-0001 §2.2 dedicated 模式的 Backend 一侧）。

一条经 mTLS 认证的持久连接，承载数十个并发调用方（WS 会话、发送逻辑、
projector、离线补拉）：连接进程只负责成帧、按请求 id 路由回复与在途超时，
不在连接进程里等待，所以慢调用不会阻塞其他调用。API 与 `imboy_journal`
facade 同签名，返回值由 `msg_journal_transport_codec` 还原成 facade 的原生
形状，调用方无需区分嵌入式与独立 Journal。

结果未知语义：wire 超时、断链、发送失败都返回 `{timeout, ServerId}`——请求
可能已被 Journal 提交，只是回复没回来。写路径据此按原幂等键重试（同
`msg_journal_writer` 的 `outcome_unknown`），读路径按不可用处理；永远不会把
未知结果当成"未提交"去创建新 ID。连接断开后按退避自动重连，在途请求一律
按未知结清；本进程不因 Journal 不可用而退出，Backend 其余功能照常运行。

Dedicated-Journal narrow transport client (Backend side of ADR-0001 §2.2).

One authenticated mTLS connection multiplexes many concurrent callers (WS
sessions, send logic, the projector, offline replay). The connection process
only frames, routes replies by request id and times out in-flight calls; it
never waits inside, so a slow call cannot block others. The API mirrors the
`imboy_journal` facade and the codec restores native shapes, so callers do
not distinguish embedded from dedicated Journal.

Unknown-outcome semantics: wire timeout, disconnect and send failure all
return `{timeout, ServerId}` — the request may already be committed with only
the reply lost. Writers retry with the original idempotency key (same as
`outcome_unknown` in `msg_journal_writer`); readers treat it as unavailable;
an unknown outcome is never mistaken for "not committed" to mint a new id.
The connection reconnects with backoff and settles in-flight calls as
unknown; this process does not exit when the Journal is unavailable.
""".

-behaviour(gen_server).

-export([
    start_link/0,
    child_spec/1,
    load_config/0,
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2
]).
-export([call_op/2]).
-export([call/3, guarded_call/3]).
-export([valid_wire_timeout/1, known_server/0]).
-export([lines_within_limit/3]).
-export([op_class/1, op_class/2]).
-export_type([operation_class/0]).

%% facade 同签名 API（msg_journal_route 逐 op 转发）。

-define(DEFAULT_MAX_RESPONSE_BYTES, 8388608).

-define(SERVER, ?MODULE).
-define(ENV_KEY, journal_transport_remote).
-define(CONFIG_KEYS, [host, port, server_name, cacertfile, certfile, keyfile]).
-define(CONNECT_TIMEOUT_MS, 3000).
-define(DEFAULT_TIMEOUT_MS, 5000).
%% 客户端等待 = 调用方 deadline + Journal 侧往返余量；再加 gen_server:call 余量。
-define(WIRE_GRACE_MS, 500).
-define(CALL_SLACK_MS, 1000).
-define(RECONNECT_MIN_MS, 200).
-define(RECONNECT_MAX_MS, 5000).

%% ===================================================================
%% API
%% ===================================================================

-spec start_link() -> {ok, pid()} | ignore | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

-spec child_spec(term()) -> supervisor:child_spec().
child_spec(_) ->
    #{
        id => ?MODULE,
        start => {?MODULE, start_link, []},
        restart => permanent,
        shutdown => 5000,
        type => worker,
        modules => [?MODULE]
    }.

guarded_call(Op, Args, Timeout) ->
    case valid_wire_timeout(Timeout) of
        true -> call(Op, Args, Timeout);
        false -> {error, invalid_timeout}
    end.

valid_wire_timeout(infinity) -> true;
valid_wire_timeout(T) -> is_integer(T) andalso T > 0.

lines_within_limit(Lines, Rest, MaxBytes) ->
    is_integer(MaxBytes) andalso MaxBytes > 0 andalso byte_size(Rest) =< MaxBytes andalso
        lists:all(fun(L) -> byte_size(L) =< MaxBytes end, Lines).

%% facade 允许 infinity；wire 侧落到 Journal 的 deadline 上限。
wait(infinity) -> ?DEFAULT_TIMEOUT_MS;
wait(Timeout) when is_integer(Timeout), Timeout > 0 -> Timeout.

%% 与 facade 一致：超时返回 {timeout, ServerId}，不向调用方抛 exit。
call(Op, Args, Timeout) ->
    Wait = wait(Timeout),
    Result =
        try
            gen_server:call(?SERVER, {call, Op, Args, Wait}, Wait + ?WIRE_GRACE_MS + ?CALL_SLACK_MS)
        catch
            exit:{timeout, _} -> {timeout, known_server()};
            exit:{noproc, _} -> {error, {journal_unavailable, client_not_started}};
            exit:{normal, _} -> {error, {journal_unavailable, client_stopping}};
            exit:{{shutdown, _}, _} -> {error, {journal_unavailable, client_stopping}}
        end,
    settle(Result).

settle({timeout, undefined}) -> {timeout, known_server()};
settle(Result) -> Result.

%% 最近一次见到的 leader：调用方的 catch 路径拿不到进程内状态，用它补齐。
known_server() ->
    persistent_term:get({?MODULE, server_id}, undefined).

%% ===================================================================
%% gen_server
%% ===================================================================

init([]) ->
    process_flag(trap_exit, true),
    Config = load_config(),
    self() ! connect,
    {ok, #{
        config => Config,
        sock => undefined,
        buf => <<>>,
        pending => #{},
        retries => 0,
        epoch => new_epoch()
    }}.

handle_call({call, _Op, _Args, _Timeout}, _From, #{sock := undefined} = State) ->
    {reply, {error, {journal_unavailable, disconnected}}, State};
handle_call({call, Op, Args, Timeout}, From, #{sock := Sock} = State) ->
    #{pending := Pending, epoch := Epoch} = State,
    ReqId = <<Epoch/binary, "-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    TRef = erlang:send_after(Timeout + ?WIRE_GRACE_MS, self(), {wire_timeout, ReqId}),
    Line = msg_journal_transport_codec:request(ReqId, Op, Args),
    case ssl:send(Sock, Line) of
        ok ->
            {noreply, State#{pending => Pending#{ReqId => {From, Op, TRef}}}};
        {error, Reason} ->
            _ = erlang:cancel_timer(TRef),
            logger:warning("journal transport send failed op=~p reason=~p", [Op, Reason]),
            %% 无法得知请求是否已部分到达：按未知结果交还。
            {reply, {timeout, known_server()}, State}
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, bad_call}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({ssl, Sock, Data}, #{sock := Sock} = State) ->
    #{buf := Buf, config := Config} = State,
    MaxLine = erlang:max(
        1024, maps:get(max_response_bytes, Config, ?DEFAULT_MAX_RESPONSE_BYTES)
    ),
    {Lines, Rest} = split_lines(<<Buf/binary, Data/binary>>),
    case lines_within_limit(Lines, Rest, MaxLine) of
        true ->
            State1 = lists:foldl(fun deliver/2, State#{buf => Rest}, Lines),
            case maps:get(sock, State1) of
                Sock ->
                    _ = ssl:setopts(Sock, [{active, once}]),
                    {noreply, State1};
                _ ->
                    {noreply, State1}
            end;
        false ->
            %% 响应行超过硬上限：不能再安全解析后续帧，关连并按未知结果结清在途。
            logger:warning("journal transport response line exceeds limit (~p), closing", [MaxLine]),
            _ = ssl:close(Sock),
            Clean = State#{sock => undefined, buf => <<>>},
            {noreply, schedule_reconnect(fail_pending(Clean))}
    end;
handle_info({ssl_closed, Sock}, #{sock := Sock} = State) ->
    logger:warning("journal transport connection closed; in-flight calls settle as unknown", []),
    {noreply, schedule_reconnect(fail_pending(State#{sock => undefined}))};
handle_info({ssl_closed, _OldSock}, State) ->
    {noreply, State};
handle_info({ssl_error, Sock, Reason}, #{sock := Sock} = State) ->
    logger:warning("journal transport socket error reason=~p", [Reason]),
    {noreply, State};
handle_info({ssl_error, _OldSock, _Reason}, State) ->
    {noreply, State};
handle_info({wire_timeout, ReqId}, #{pending := Pending} = State) ->
    case maps:take(ReqId, Pending) of
        error ->
            {noreply, State};
        {{From, _Op, TRef}, Pending1} ->
            _ = erlang:cancel_timer(TRef),
            %% 请求可能已提交、只是回复未归：UNKNOWN，而非"未提交"。
            gen_server:reply(From, {timeout, known_server()}),
            {noreply, State#{pending => Pending1}}
    end;
handle_info(connect, #{sock := undefined} = State) ->
    connect(State);
handle_info(connect, State) ->
    {noreply, State};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, #{sock := Sock}) when Sock =/= undefined ->
    _ =
        try
            ssl:close(Sock)
        catch
            _:_ -> ok
        end,
    ok;
terminate(_Reason, _State) ->
    ok.

%% ===================================================================
%% 回复路由
%% ===================================================================

split_lines(Bin) ->
    split_lines(Bin, []).

split_lines(Bin, Acc) ->
    case binary:split(Bin, <<"\n">>) of
        [Line, Rest] -> split_lines(Rest, [Line | Acc]);
        [Tail] -> {lists:reverse(Acc), Tail}
    end.

deliver(Line, #{pending := Pending} = State) ->
    Resolve = fun(ReqId) ->
        case maps:find(ReqId, Pending) of
            {ok, {_From, Op, _TRef}} -> Op;
            error -> unknown
        end
    end,
    case msg_journal_transport_codec:decode(Line, Resolve) of
        {ReqId, Result} when is_binary(ReqId) ->
            case maps:take(ReqId, Pending) of
                error ->
                    %% 已超时结清后晚到的回复：调用方已按未知处理并重试。
                    logger:warning("journal transport late reply dropped req=~s", [ReqId]),
                    State;
                {{From, _Op, TRef}, Pending1} ->
                    _ = erlang:cancel_timer(TRef),
                    Final = settle(Result),
                    gen_server:reply(From, Final),
                    remember_server(Final),
                    State#{pending => Pending1}
            end;
        {undefined, {error, {journal_transport_bad_reply, Tag}} = Bad} ->
            logger:warning("journal transport undecodable reply reason=~p bytes=~p", [
                Tag, byte_size(Line)
            ]),
            fail_pending(State#{last_error => Bad});
        {undefined, {error, _} = Bad} ->
            logger:warning("journal transport rejected reply reason=~p", [Bad]),
            State
    end.

%% 在途调用一律按未知结果结清（断链 / 不可解码的回复流）。
fail_pending(#{pending := Pending} = State) ->
    maps:fold(
        fun(_ReqId, {From, _Op, TRef}, _Acc) ->
            _ = erlang:cancel_timer(TRef),
            gen_server:reply(From, {timeout, known_server()})
        end,
        ok,
        Pending
    ),
    State#{pending => #{}}.

remember_server(Result) ->
    case server_of(Result) of
        undefined ->
            ok;
        Server ->
            case known_server() of
                Server -> ok;
                _ -> persistent_term:put({?MODULE, server_id}, Server)
            end
    end.

server_of({ok, _, Server}) -> Server;
server_of({timeout, Server}) -> Server;
server_of(_) -> undefined.

%% ===================================================================
%% 连接管理
%% ===================================================================

%% remote 模式下配置缺失是部署错误：启动即失败（fail-fast），不降级。
load_config() ->
    case application:get_env(imboy, ?ENV_KEY, undefined) of
        Config when is_map(Config) ->
            Missing = [K || K <- ?CONFIG_KEYS, not maps:is_key(K, Config)],
            case Missing of
                [] -> Config;
                _ -> erlang:error({invalid_config, ?ENV_KEY, {missing_keys, Missing}})
            end;
        Other ->
            erlang:error({invalid_config, ?ENV_KEY, Other})
    end.

connect(#{config := Config} = State) ->
    logger:info("journal transport connecting ~ts:~p", [
        maps:get(host, Config), maps:get(port, Config)
    ]),
    case
        ssl:connect(
            maps:get(host, Config), maps:get(port, Config), ssl_opts(Config), ?CONNECT_TIMEOUT_MS
        )
    of
        {ok, Sock} ->
            _ = ssl:setopts(Sock, [{active, once}]),
            {noreply, State#{sock => Sock, buf => <<>>, retries => 0, epoch => new_epoch()}};
        {error, Reason} ->
            logger:warning("journal transport connect failed reason=~p", [Reason]),
            {noreply, schedule_reconnect(State)}
    end.

schedule_reconnect(#{retries := N} = State) ->
    Retries = N + 1,
    Delay = erlang:min(?RECONNECT_MAX_MS, ?RECONNECT_MIN_MS * (1 bsl erlang:min(Retries - 1, 5))),
    _ = erlang:send_after(Delay, self(), connect),
    State#{sock => undefined, retries => Retries}.

ssl_opts(Config) ->
    [
        {verify, verify_peer},
        {versions, ['tlsv1.3', 'tlsv1.2']},
        {cacertfile, maps:get(cacertfile, Config)},
        {certfile, maps:get(certfile, Config)},
        {keyfile, maps:get(keyfile, Config)},
        %% SNI + 服务端证书主机名校验：没有它 verify_peer 不校验对端身份。
        {server_name_indication, unicode:characters_to_list(maps:get(server_name, Config))},
        {active, false},
        %% raw 块配合 handle_info 中 Buf/split_lines 自行分帧并施加响应行硬上限。
        {packet, raw},
        {mode, binary},
        {nodelay, true},
        {keepalive, true}
    ].

new_epoch() ->
    binary:encode_hex(crypto:strong_rand_bytes(4), lowercase).

% ===================================================================
% 通用委托入口（route dispatch 的唯一 client 面）
% ===================================================================

% @doc 单入口委托：route 分流到本模块的唯一 op 面。special 类 op 保有
% 本地守卫/静态校验（在 msg_journal_transport_ops，apply 语义不变）；
% 纯委托 op 按 op_class 记录的原 call/guarded_call 风格直发。
-spec call_op(atom(), [term()]) -> term().
call_op(Op, Args) ->
    case op_class(Op, length(Args)) of
        invalid -> {error, invalid_operation};
        special -> apply(msg_journal_transport_ops, Op, Args);
        call -> call(Op, Args, deadline(Op, Args));
        guarded_call -> guarded_call(Op, Args, lists:last(Args))
    end.

%% These facade calls do not carry a timeout. The partition is data, not a deadline.
deadline(checkpoint_position, _) -> ?DEFAULT_TIMEOUT_MS;
deadline(_, []) -> ?DEFAULT_TIMEOUT_MS;
deadline(_, Args) -> lists:last(Args).

-type operation_class() :: special | call | guarded_call | invalid.

-spec op_class(atom()) -> operation_class().
op_class(Op) ->
    {_, Class} = operation(Op),
    Class.

-spec op_class(atom(), non_neg_integer()) -> operation_class().
op_class(Op, Arity) ->
    case operation(Op) of
        {Arity, Class} -> Class;
        _ -> invalid
    end.

%% Keep exported arity and transport policy together for both routing modes.
operation(activate_partition_cutover) -> {7, call};
operation(admit_channel_group_member) -> {8, guarded_call};
operation(append_c2c_action) -> {4, special};
operation(append_c2c_mutation) -> {4, special};
operation(append_device_ack) -> {4, special};
operation(append_fenced_event) -> {3, special};
operation(append_group_action) -> {5, special};
operation(append_group_device_ack) -> {5, special};
operation(append_group_with_sequence) -> {6, special};
operation(append_s2c_delete) -> {6, special};
operation(append_s2c_device_ack) -> {3, special};
operation(channel_audience) -> {3, special};
operation(expiring_grant) -> {3, special};
operation(fenced_event_receipt) -> {3, special};
operation(fenced_partition_progress) -> {3, special};
operation(group_action_recipients) -> {4, special};
operation(group_member_status_batch) -> {4, special};
operation(group_send_context) -> {4, special};
operation(partition_owner) -> {2, special};
operation(revoke_group_parent_member) -> {8, guarded_call};
operation(scheduled_recipient_mutation) -> {6, call};
operation(set_lease_fence) -> {4, special};
operation(verify_fenced_event) -> {2, special};
operation(verify_s2c_delete) -> {2, special};
operation(verify_s2c_device_ack) -> {2, special};
operation(append_c2c_message_ack) -> {3, call};
operation(append_if_owner_and_lease) -> {4, call};
operation(append_if_owner_and_revisions) -> {5, guarded_call};
operation(append_recipient) -> {5, call};
operation(append_recipient_at) -> {6, call};
operation(c2c_mutation_accepted_at) -> {2, call};
operation(c2c_projected_read_source_positions) -> {2, call};
operation(c2c_replay_refs) -> {4, call};
operation(check_c2c_lease) -> {2, call};
operation(check_session_lease) -> {2, call};
operation(checkpoint) -> {4, call};
operation(checkpoint_position) -> {2, call};
operation(complete_recipient_hint) -> {3, call};
operation(confirmed_c2c_devices) -> {5, call};
operation(current_lease_versions) -> {3, call};
operation(due_recipient_hints) -> {2, call};
operation(ensure_enterprise_lease_versions_at) -> {3, guarded_call};
operation(ensure_lease_versions) -> {3, call};
operation(get_event) -> {2, call};
operation(group_member_status) -> {5, call};
operation(health) -> {0, call};
operation(list_partitions) -> {0, call};
operation(overview) -> {0, call};
operation(partition_cutover) -> {2, call};
operation(projection_witness) -> {2, call};
operation(projection_binding) -> {2, call};
operation(projection_progress) -> {2, call};
operation(projection_submit) -> {2, call};
operation(partition_head) -> {2, call};
operation(read_partition_page) -> {4, call};
operation(scheduled_recipient_holds) -> {4, call};
operation(verify_c2c_mutation) -> {2, call};
operation(verify_recipient) -> {2, call};
operation(activate_group_baseline) -> {6, guarded_call};
operation(supports_personal_group_activation) -> {1, guarded_call};
operation(supports_workspace_group_activation) -> {1, guarded_call};
operation(c2g_attachment_write_ready) -> {1, guarded_call};
operation(c2g_attachment_reader_identity) -> {1, guarded_call};
operation(bind_group_moderation_roles) -> {5, guarded_call};
operation(bind_parent_group_moderation_roles) -> {5, guarded_call};
operation(activate_parent_group_baseline) -> {7, guarded_call};
operation(append) -> {2, guarded_call};
operation(append_authorized_group_mute) -> {4, guarded_call};
operation(append_cs_device_ack) -> {3, guarded_call};
operation(append_cs_widget_event) -> {3, guarded_call};
operation(append_enterprise_c2c) -> {5, guarded_call};
operation(append_enterprise_channel) -> {4, guarded_call};
operation(append_enterprise_group) -> {7, guarded_call};
operation(append_enterprise_system_group) -> {6, guarded_call};
operation(append_group_alias) -> {6, guarded_call};
operation(append_group_mute) -> {5, guarded_call};
operation(append_group_role_change) -> {4, guarded_call};
operation(append_rtc_signal) -> {4, guarded_call};
operation(c2c_mutation_replay_refs) -> {4, guarded_call};
operation(c2c_read_source_positions) -> {2, guarded_call};
operation(check_group_action_replay) -> {5, guarded_call};
operation(check_group_alias_notice) -> {8, guarded_call};
operation(check_group_mute_notice) -> {8, guarded_call};
operation(check_group_parent_authority) -> {5, guarded_call};
operation(check_group_replay_tenure) -> {5, guarded_call};
operation(check_group_role_notice) -> {5, guarded_call};
operation(check_rtc_delivery_leases) -> {4, guarded_call};
operation(check_rtc_sender_at_head) -> {3, guarded_call};
operation(check_rtc_sibling_leases) -> {4, guarded_call};
operation(check_s2c_group_recipient) -> {5, guarded_call};
operation(claim_external_enterprise_receipt) -> {4, guarded_call};
operation(cs_conversation_replay) -> {3, guarded_call};
operation(cs_conversation_response) -> {3, guarded_call};
operation(cs_legacy_reservation) -> {4, guarded_call};
operation(cs_widget_receipt) -> {3, guarded_call};
operation(cs_widget_replay) -> {3, guarded_call};
operation(cs_widget_response) -> {3, guarded_call};
operation(dissolve_group) -> {5, guarded_call};
operation(enable_group_encryption) -> {5, guarded_call};
operation(enterprise_group_send_context) -> {4, guarded_call};
operation(enterprise_system_group_send_context) -> {7, guarded_call};
operation(enterprise_system_group_member_context) -> {2, guarded_call};
operation(mutate_enterprise_system_group_members) -> {4, guarded_call};
operation(enterprise_system_group_member_receipt) -> {4, guarded_call};
operation(enterprise_system_group_member_publication) -> {3, guarded_call};
operation(settle_enterprise_system_group_member_receipt) -> {4, guarded_call};
operation(enterprise_nonce_cutover) -> {3, guarded_call};
operation(enterprise_receipt_cutover) -> {3, guarded_call};
operation(group_action_replay_ranges) -> {2, guarded_call};
operation(group_alias_member_context) -> {3, guarded_call};
operation(group_parent_departure_ready) -> {5, guarded_call};
operation(group_parent_departure_snapshot) -> {7, guarded_call};
operation(group_rejoin_context) -> {5, guarded_call};
operation(group_replay_ranges) -> {2, guarded_call};
operation(group_role_receipt) -> {4, guarded_call};
operation(hold_group_parent_authority) -> {6, guarded_call};
operation(leave_group) -> {5, guarded_call};
operation(remove_group_member) -> {5, guarded_call};
operation(parent_group_moderation_roles_ready) -> {5, guarded_call};
operation(peer_leave_status) -> {8, guarded_call};
operation(personal_group_scope_ready) -> {4, guarded_call};
operation(publish_enterprise_resource) -> {3, guarded_call};
operation(publish_group_parent_authority) -> {7, guarded_call};
operation(read_rtc_call) -> {3, guarded_call};
operation(record_personal_group_scope) -> {4, guarded_call};
operation(rejoin_group) -> {9, guarded_call};
operation(reserve_enterprise_nonce) -> {4, guarded_call};
operation(revision_fence) -> {3, guarded_call};
operation(s2c_group_recipient_status) -> {6, guarded_call};
operation(s2c_replay_refs) -> {4, guarded_call};
operation(set_group_member) -> {6, guarded_call};
operation(settle_external_enterprise_receipt) -> {4, guarded_call};
operation(supports_channel_admission) -> {1, guarded_call};
operation(supports_read_only_group_parent) -> {1, guarded_call};
operation(verify_cs_device_ack) -> {2, guarded_call};
operation(_) -> {undefined, invalid}.
