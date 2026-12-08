-module(msg_journal_backlog_delivery).
-moduledoc """
停库期 c2c 积压的在线补投（PG30 残余收口 quote/burn realtime 投递面）。

msg_store_worker 的 c2c 排水终点（do_write 写正式表成功后）调用
maybe_deliver/1 做一次性补偿推送。判重用时间窗：行的 accepted_at 距今超过
{imboy, projected_delivery_backlog_secs, 默认 30} 秒才补投——正常路径
append→排水秒级完成且 after_append 已实时投递，窗内行一律跳过；超窗即
停库积压特征（实时投递面当年不可用或 quote/burn 形态未放行，恢复投影后
此前只靠客户端拉取）。配置 0 或非法值 = 禁用。

宁重投不漏投：极端排水延迟下可能与历史在线投递双投，由客户端按 msg_id
幂等兜底；漏投则消息静默滞留到下次拉取，代价更高且更难恢复。

信封构造与 msg_journal_c2c_delivery:notify 同款（直接复用其本体：
message_ds:offline_envelope + committed_seq 观测 + 会话租约守卫的
journal offer），conv_seq 从排水行取；仅对端在线（imboy_syn 注册成员）
才推。e2ee 密文不在补投面放行（E2EE=属主 TODO）。
""".

-export([maybe_deliver/1]).

-define(DEFAULT_BACKLOG_SECS, 30).
-define(WINDOW_KEY, projected_delivery_backlog_secs).

%% 总入口：永不抛出。写正式表已成功，投递是尽力而为的补偿动作，任何异常
%% 只记日志并收敛为 {error, _}，绝不让排水行被判写失败而重试。
maybe_deliver(Row) when is_map(Row) ->
    try deliver_windowed(Row) of
        {error, _} = Error ->
            logger:warning("Journal backlog delivery skipped: ~p", [Error]),
            Error;
        Result ->
            Result
    catch
        Class:Reason ->
            logger:warning("Journal backlog delivery failed: ~p:~p", [Class, Reason]),
            {error, backlog_delivery_unavailable}
    end;
maybe_deliver(_) ->
    {ok, skipped}.

deliver_windowed(Row) ->
    case application:get_env(imboy, ?WINDOW_KEY, ?DEFAULT_BACKLOG_SECS) of
        Secs when is_integer(Secs), Secs > 0 ->
            case backlogged(Row, Secs) of
                true -> deliver_now(Row);
                false -> {ok, skipped}
            end;
        _ ->
            {ok, disabled}
    end.

%% 时间窗判重：accepted_at 可解析且距今 > 窗口秒数才视为停库积压。
%% accepted_at 缺失/不可解析（R03 之前的旧行）→ 无可信积压信号，跳过：
%% 旧行的实时投递归属历史投递面，不在此抢（宁重投的前提是"确实超窗"）。
backlogged(#{<<"accepted_at">> := AcceptedAt}, WindowSecs) when
    is_binary(AcceptedAt), byte_size(AcceptedAt) > 0
->
    case elib_dt:rfc3339_to(AcceptedAt, millisecond) of
        AcceptedMs when is_integer(AcceptedMs) ->
            erlang:system_time(millisecond) - AcceptedMs > WindowSecs * 1000;
        _ ->
            false
    end;
backlogged(_Row, _WindowSecs) ->
    false.

deliver_now(Row) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            notify(Tenant, Row);
        _ ->
            %% 未配置投递租户 = 带会话租约守卫的 offer 协议无从谈起，跳过。
            {ok, skipped}
    end.

%% 排水行（msg_store_staging claim 列）→ notify 的 journal 事件信封形态：
%% payload 列（JSONB text；旧行可能是双编码 JSON 字符串）对位 payload_json。
%% conv_seq 缺失/非法 = 无序号可投影的信封，宁漏不乱（客户端按 conv_seq
%% 排序），交由拉取面兜底。
notify(Tenant, #{<<"to_id">> := To, <<"conv_seq">> := ConvSeq} = Row) when
    is_integer(ConvSeq), ConvSeq > 0
->
    RowJournal = Row#{<<"payload_json">> => payload_json(maps:get(<<"payload">>, Row, <<>>))},
    msg_journal_c2c_delivery:notify(Tenant, To, RowJournal, ConvSeq);
notify(_Tenant, _Row) ->
    {error, backlog_conv_seq_missing}.

%% 与 msg_store_worker:unwrap_staging_payload/1 同款（该模块不外发，此处
%% 复刻）：JSONB 列旧行可能是双编码 JSON 字符串，剥一层外壳取回原文。
payload_json(<<"\"", _/binary>> = Bin) ->
    try jsone:decode(Bin) of
        Str when is_binary(Str) -> Str;
        _ -> Bin
    catch
        _:_ -> Bin
    end;
payload_json(Payload) ->
    Payload.
