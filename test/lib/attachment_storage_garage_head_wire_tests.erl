-module(attachment_storage_garage_head_wire_tests).
-include_lib("eunit/include/eunit.hrl").

%%% Reproduce and guard the wire-level SigV4 contract of server-side presigned HEAD
%%% (attachment_storage_garage:head_bounded/1). The loopback server verifies the
%%% signature from the bytes gun actually put on the wire, so any divergence in
%%% method, Host/port, path or query encoding is caught before it reaches Garage
%%% as 403 Invalid signature. No signed URL, credential or signature is logged.

-define(AK, <<"GKHEADWIRETEST000000000000">>).
-define(SK, <<"skheadwiretest0123456789abcdef0123456789abcdef0123456789abcdef">>).
-define(REGION, <<"garage">>).
-define(BUCKET, <<"head-wire-bucket">>).
-define(KEY, <<"direct-c/u1/c2c/20261224/fid/photo.png/0123456789abcdef">>).

wire_signature_matches_test_() ->
    {timeout, 35, ?_test(wire_case(identity, {ok, any}))}.

%% A proxy that rewrites Host (or a client that resolves a different authority)
%% produces the exact observed Garage symptom: 403 Invalid signature.
wire_host_rewrite_forbidden_test_() ->
    {timeout, 35, ?_test(wire_case(host_rewrite, {error, {storage_status, 403}}))}.

%% A proxy that rewrites HEAD to GET breaks the method bound in the query signature.
wire_method_rewrite_forbidden_test_() ->
    {timeout, 35, ?_test(wire_case(method_rewrite, {error, {storage_status, 403}}))}.

wire_case(Mutation, Expected) ->
    {ok, _} = application:ensure_all_started(inets),
    {ok, _} = application:ensure_all_started(ssl),
    {ok, Listener} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127, 0, 0, 1}}]),
    {ok, {_, Port}} = inet:sockname(Listener),
    Endpoint = iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port)]),
    Cfg = #{
        endpoint => Endpoint,
        bucket => ?BUCKET,
        region => ?REGION,
        access_key => ?AK,
        secret_key => ?SK
    },
    I = #{
        endpoint => Endpoint,
        container => ?BUCKET,
        key => ?KEY,
        garage_config => Cfg
    },
    Owner = self(),
    {Server, Monitor} = spawn_monitor(fun() -> serve(Listener, Mutation, Owner) end),
    try
        Result = attachment_storage_garage:head_bounded(I),
        case Expected of
            {ok, _} ->
                ?assertMatch({ok, #{size := 26, content_type := <<"image/png">>}}, Result);
            _ ->
                ?assertEqual(Expected, Result)
        end,
        receive
            {wire, Mutation, Valid} -> ?assertEqual(Mutation =:= identity, Valid)
        after 5000 -> error(wire_check_missing)
        end,
        receive
            {'DOWN', Monitor, process, Server, normal} -> ok
        after 5000 -> error(wire_server_not_closed)
        end
    after
        gen_tcp:close(Listener),
        exit(Server, kill),
        erlang:demonitor(Monitor, [flush])
    end.

serve(Listener, Mutation, Owner) ->
    {ok, Socket} = gen_tcp:accept(Listener, 5000),
    try
        Request = read_request(Socket, <<>>),
        {RequestLine, Headers} = parse_request(Request),
        [Method, Target | _] = binary:split(RequestLine, <<" ">>, [global]),
        {Path, Query} = split_target(Target),
        {WireMethod, WireHost} =
            case Mutation of
                host_rewrite -> {Method, <<"imboy-public.s3.imboy.pub">>};
                method_rewrite -> {<<"GET">>, host_header(Headers)};
                identity -> {Method, host_header(Headers)}
            end,
        Valid = verify_wire_signature(WireMethod, Path, Query, WireHost),
        Owner ! {wire, Mutation, Valid},
        Status =
            case Valid of
                true -> <<"200 OK">>;
                false -> <<"403 Forbidden">>
            end,
        ok = gen_tcp:send(Socket, [
            "HTTP/1.1 ",
            Status,
            "\r\nContent-Length: 26\r\nContent-Type: image/png\r\n",
            "ETag: \"wiretest\"\r\nConnection: close\r\n\r\n"
        ])
    after
        gen_tcp:close(Socket)
    end.

read_request(Socket, Bytes) when byte_size(Bytes) < 65536 ->
    case binary:match(Bytes, <<"\r\n\r\n">>) of
        nomatch ->
            {ok, Chunk} = gen_tcp:recv(Socket, 0, 5000),
            read_request(Socket, <<Bytes/binary, Chunk/binary>>);
        _ ->
            Bytes
    end.

parse_request(Request) ->
    [Line | Rest] = binary:split(Request, <<"\r\n">>, [global]),
    Headers = lists:foldl(
        fun(Raw, Acc) ->
            case binary:split(Raw, <<":">>) of
                [K, V] -> [{string:lowercase(K), string:trim(V)} | Acc];
                _ -> Acc
            end
        end,
        [],
        [H || H <- Rest, H =/= <<>>]
    ),
    {Line, Headers}.

host_header(Headers) ->
    case lists:keyfind(<<"host">>, 1, Headers) of
        {_, H} -> H;
        false -> <<>>
    end.

split_target(Target) ->
    case binary:split(Target, <<"?">>) of
        [Path, Query] -> {Path, Query};
        [Path] -> {Path, <<>>}
    end.

%% Recompute SigV4 from the wire request; X-Amz-Signature is excluded from the
%% canonical query, matching AWS SigV4 and Garage's canonical_request().
verify_wire_signature(Method, Path, Query, Host) ->
    Params = binary:split(Query, <<"&">>, [global]),
    {Pairs, SigBin} = lists:foldl(
        fun(P, {Acc, Sig}) ->
            case binary:split(P, <<"=">>) of
                [<<"X-Amz-Signature">>, S] -> {Acc, S};
                [K, V] -> {[{K, V} | Acc], Sig}
            end
        end,
        {[], undefined},
        Params
    ),
    case SigBin of
        undefined ->
            false;
        _ ->
            CanonicalQuery =
                iolist_to_binary(
                    lists:join(
                        <<"&">>, lists:sort([<<K/binary, "=", V/binary>> || {K, V} <- Pairs])
                    )
                ),
            CanonicalHeaders = <<"host:", Host/binary, "\n">>,
            CanonicalRequest = iolist_to_binary([
                Method,
                "\n",
                Path,
                "\n",
                CanonicalQuery,
                "\n",
                CanonicalHeaders,
                "\n",
                "host\nUNSIGNED-PAYLOAD"
            ]),
            Date = proplists:get_value(<<"X-Amz-Date">>, Pairs, <<>>),
            DateStr = binary:part(Date, 0, min(8, byte_size(Date))),
            Scope = <<DateStr/binary, "/", ?REGION/binary, "/s3/aws4_request">>,
            StringToSign = iolist_to_binary([
                "AWS4-HMAC-SHA256\n",
                Date,
                "\n",
                Scope,
                "\n",
                hex(crypto:hash(sha256, CanonicalRequest))
            ]),
            K1 = crypto:mac(hmac, sha256, <<"AWS4", ?SK/binary>>, DateStr),
            K2 = crypto:mac(hmac, sha256, K1, ?REGION),
            K3 = crypto:mac(hmac, sha256, K2, <<"s3">>),
            SignKey = crypto:mac(hmac, sha256, K3, <<"aws4_request">>),
            SigBin =:= hex(crypto:mac(hmac, sha256, SignKey, StringToSign))
    end.

hex(Bin) ->
    iolist_to_binary([io_lib:format("~2.16.0b", [B]) || <<B>> <= Bin]).
