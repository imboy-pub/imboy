-module(bot_webhook_delivery_sender).

-moduledoc "Bot 出站投递 sender（WH-01）—— pinned IP 防 DNS rebinding，TLS SNI/Host 用原域名。".
%%%
% WH-01 出站投递 sender：连接 pinned IP（防 DNS rebinding），TLS SNI/Host 用原域名，
% 证书 verify_peer + 系统 CA 池（OTP public_key:cacerts_get/0）；
% http 明文仅 test/local profile 的 loopback fixture 可用（guard 已限制）。
% 手写 HTTP/1.1 POST（content-length 定长），返回 {ok, StatusCode} | {error, Reason}；
% 不解析/不保存响应正文。
%
% FULL-03 加固（plan-full §7「timeout、response cap」）：
%   * 超时：连接/响应各自有**有界**超时（默认 8000ms），并共享总预算；应用环境
%     bot_webhook_timeout_ms 可覆盖，夹紧到 [100, 30000]——出站超时是
%     防挂死/防 SSRF 慢速读取的一部分，只能收紧，不能被关掉。
%   * response cap：只读到响应头结束（\r\n\r\n）为止，头上限
%     response_cap_bytes/0（64KiB），超限 {error, head_too_large}；
%     不继续读取正文；最后一个接收块可能同时带有正文，解析时仅保留头部，
%     随后关闭 socket，不累计响应体。
%   * redirect：3xx 只作为状态码返回（上层判为可重试失败），**不跟随**
%     Location——不产生第二次出站（SSRF 跳板防护）。
%%%

-export([post/7, ssl_opts/1, timeouts/0, response_cap_bytes/0]).

-define(DEFAULT_TIMEOUT_MS, 8000).
-define(MIN_TIMEOUT_MS, 100).
-define(MAX_TIMEOUT_MS, 30000).
-define(MAX_RESP_HEAD_BYTES, 65536).

%% @doc 出站超时（连接 / 响应，毫秒）。生产默认 8000；env 覆盖夹紧到
%% [100, 30000]，非法值回落默认（0/负数/无限一律不接受）。
-spec timeouts() -> {pos_integer(), pos_integer()}.
timeouts() ->
    Ms = clamp_timeout(config_ds:env(bot_webhook_timeout_ms, ?DEFAULT_TIMEOUT_MS)),
    {Ms, Ms}.

clamp_timeout(Ms) when is_integer(Ms), Ms >= ?MIN_TIMEOUT_MS, Ms =< ?MAX_TIMEOUT_MS -> Ms;
clamp_timeout(_) -> ?DEFAULT_TIMEOUT_MS.

%% @doc 响应头字节上限（不继续读取正文；超限即失败，不静默截断）。
-spec response_cap_bytes() -> pos_integer().
response_cap_bytes() ->
    ?MAX_RESP_HEAD_BYTES.

%% @doc 发送 POST。IP/Port/PathQS/Host 来自 guard 的 pin 结果。
-spec post(
    inet:ip_address(),
    inet:port_number(),
    boolean(),
    binary(),
    binary(),
    [{binary(), binary()}],
    binary()
) ->
    {ok, pos_integer()} | {error, term()}.
post(IP, Port, IsTls, PathQS, Host, Headers, Body) ->
    imboy_dependency_http:run(webhook, fun(GuardDeadline) ->
        post_until(IP, Port, IsTls, PathQS, Host, Headers, Body, GuardDeadline)
    end).

post_until(IP, Port, IsTls, PathQS, Host, Headers, Body, GuardDeadline) ->
    {ConnectMs, RespMs} = timeouts(),
    Deadline = min(GuardDeadline, erlang:monotonic_time(millisecond) + ConnectMs + RespMs),
    case
        gen_tcp:connect(
            IP,
            Port,
            [
                binary,
                {active, false},
                {nodelay, true},
                {send_timeout, ConnectMs},
                {send_timeout_close, true}
            ],
            imboy_dependency_http:timeout(Deadline, ConnectMs)
        )
    of
        {ok, Sock} when IsTls ->
            try
                case ssl:connect(Sock, ssl_opts(Host), min(ConnectMs, remaining(Deadline))) of
                    {ok, TlsSock} ->
                        try
                            request(
                                ssl,
                                TlsSock,
                                PathQS,
                                Host,
                                Headers,
                                Body,
                                response_deadline(Deadline, RespMs)
                            )
                        after
                            close(ssl, TlsSock)
                        end;
                    {error, Reason} ->
                        {error, {tls_connect, Reason}}
                end
            after
                close(gen_tcp, Sock)
            end;
        {ok, Sock} ->
            try
                request(
                    gen_tcp,
                    Sock,
                    PathQS,
                    Host,
                    Headers,
                    Body,
                    response_deadline(Deadline, RespMs)
                )
            after
                close(gen_tcp, Sock)
            end;
        {error, Reason} ->
            {error, {connect, Reason}}
    end.

request(Transport, Sock, PathQS, Host, ExtraHeaders, Body, Deadline) ->
    Hdrs = [
        {<<"host">>, Host},
        {<<"user-agent">>, <<"IMBoy-Webhook/1.0">>},
        {<<"content-type">>, <<"application/json">>},
        {<<"content-length">>, integer_to_binary(byte_size(Body))},
        {<<"connection">>, <<"close">>}
        | ExtraHeaders
    ],
    Req = iolist_to_binary(
        [
            <<"POST ">>,
            PathQS,
            <<" HTTP/1.1\r\n">>,
            [[K, <<": ">>, V, <<"\r\n">>] || {K, V} <- Hdrs],
            <<"\r\n">>,
            Body
        ]
    ),
    case send(Transport, Sock, Req, remaining(Deadline)) of
        ok -> read_status(Transport, Sock, Deadline);
        {error, Reason} -> {error, {send, Reason}}
    end.

%% 读状态行 + 头，取 status code（头结束后不继续读取正文；
%% 头累计超 response_cap_bytes/0 即失败——不静默截断）。
read_status(Transport, Sock, Deadline) ->
    case read_head(Transport, Sock, <<>>, Deadline) of
        {ok, HeadBin} ->
            case
                re:run(
                    HeadBin,
                    <<"HTTP/[0-9.]+ ([0-9]{3})">>,
                    [{capture, [1], binary}]
                )
            of
                {match, [CodeBin]} ->
                    {ok, binary_to_integer(CodeBin)};
                _ ->
                    {error, bad_status_line}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

read_head(Transport, Sock, Acc, Deadline) ->
    Result =
        case remaining(Deadline) of
            0 -> {error, timeout};
            Timeout -> Transport:recv(Sock, 0, Timeout)
        end,
    case Result of
        {ok, Data} ->
            Acc2 = <<Acc/binary, Data/binary>>,
            case binary:match(Acc2, <<"\r\n\r\n">>) of
                nomatch when byte_size(Acc2) < ?MAX_RESP_HEAD_BYTES ->
                    read_head(Transport, Sock, Acc2, Deadline);
                nomatch ->
                    {error, head_too_large};
                {End, 4} when End + 4 =< ?MAX_RESP_HEAD_BYTES ->
                    {ok, binary:part(Acc2, 0, End + 4)};
                _ ->
                    {error, head_too_large}
            end;
        {error, Reason} ->
            {error, {recv, Reason}}
    end.

remaining(Deadline) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).

response_deadline(Deadline, ResponseMs) ->
    min(Deadline, erlang:monotonic_time(millisecond) + ResponseMs).

send(_Transport, _Sock, _Request, 0) ->
    {error, timeout};
send(Transport, Sock, Request, Timeout) ->
    Opts = [{send_timeout, Timeout}, {send_timeout_close, true}],
    Result =
        case Transport of
            gen_tcp -> inet:setopts(Sock, Opts);
            ssl -> ssl:setopts(Sock, Opts)
        end,
    case Result of
        ok -> Transport:send(Sock, Request);
        Error -> Error
    end.

close(Transport, Sock) ->
    try
        Transport:close(Sock)
    catch
        _:_ -> ok
    end.

ssl_opts(Host) ->
    Hostname = binary_to_list(Host),
    Cacerts =
        try public_key:cacerts_get() of
            Cs when is_list(Cs) -> Cs
        catch
            _:_ -> []
        end,
    [
        {server_name_indication, Hostname},
        {verify, verify_peer},
        {cacerts, Cacerts},
        {customize_hostname_check, [
            {match_fun, public_key:pkix_verify_hostname_match_fun(https)}
        ]},
        {depth, 4}
    ].
