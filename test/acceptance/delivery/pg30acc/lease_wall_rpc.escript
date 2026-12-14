#!/usr/bin/env escript
%%! -name pg30diag@127.0.0.1
%% pg30 租约墙诊断 RPC 辅助（仅隔离验收栈）。
%% 用法: escript lease_wall_rpc.escript <node> <cookie> <cmd> [args]
%%   env                     读 journal_lease_ttl_seconds 的显式设置状态
%%   set_ttl <seconds>       运行时压缩 TTL（不改系统时钟）
%%   unset_ttl               恢复（删除显式设置）
%%   l2 <tokenfile> <peer>   按 Sid=sha256(token) 读 L2 租约的时间字段（不打印 token/签名）
%%   mem                     depcache 数据表占用与上限
main([NodeName, Cookie | [Cmd | Args]]) ->
    Node = list_to_atom(NodeName),
    erlang:set_cookie(node(), list_to_atom(Cookie)),
    pong = net_adm:ping(Node),
    run(Node, Cmd, Args);
main(_) ->
    io:format("usage: lease_wall_rpc.escript <node> <cookie> <cmd> [args]~n"),
    halt(2).

run(Node, "env", []) ->
    case rpc:call(Node, application, get_env, [imboy, journal_lease_ttl_seconds]) of
        undefined -> io:format("journal_lease_ttl_seconds=undefined (default 2040)~n");
        {ok, V} -> io:format("journal_lease_ttl_seconds=~p~n", [V])
    end;
run(Node, "set_ttl", [TtlStr]) ->
    Ttl = list_to_integer(TtlStr),
    true = Ttl > 0 andalso Ttl =< 36000,
    ok = rpc:call(Node, application, set_env, [imboy, journal_lease_ttl_seconds, Ttl]),
    io:format("set journal_lease_ttl_seconds=~p~n", [Ttl]);
run(Node, "unset_ttl", []) ->
    ok = rpc:call(Node, application, unset_env, [imboy, journal_lease_ttl_seconds]),
    io:format("unset journal_lease_ttl_seconds~n");
run(Node, "l2", [TokenFile, PeerStr]) ->
    {ok, Bin} = file:read_file(TokenFile),
    Token = string:trim(Bin),
    Sid = binary:encode_hex(crypto:hash(sha256, Token)),
    Peer = list_to_integer(PeerStr),
    Key = {local_cache, {msg_journal_c2c_lease_cache, c2c_peer_lease, Sid, Peer}},
    case rpc:call(Node, imboy_cache, get, [Key]) of
        {ok, {#{proof := Proof, until_mono := UntilMono}, _Sig}} ->
            #{issued_at_ms := I, expires_at_ms := E} = Proof,
            Now = os:system_time(millisecond),
            io:format("l2 present sid_prefix=~s peer=~p issued_at_ms=~p expires_at_ms=~p "
                      "lifetime_s=~.1f remaining_s=~.1f until_mono_in_s=~.1f~n",
                      [binary:part(Sid, {0, 8}), Peer, I, E, (E - I) / 1000, (E - Now) / 1000,
                       (UntilMono - erlang:monotonic_time(millisecond)) / 1000]);
        Other ->
            io:format("l2 absent sid_prefix=~s peer=~p raw=~p~n",
                      [binary:part(Sid, {0, 8}), Peer, Other])
    end;
run(Node, "mem", []) ->
    Data = list_to_atom("d:imboy_cache"),
    Words = rpc:call(Node, ets, info, [Data, memory]),
    Size = rpc:call(Node, ets, info, [Data, size]),
    MaxMb = case rpc:call(Node, application, get_env, [imboy, depcache]) of
        {ok, Args} when is_list(Args) ->
            case lists:keyfind(depcache_memory_max, 1, Args) of
                {_, V} when is_integer(V), V > 0 -> V;
                _ -> 100
            end;
        _ -> 100
    end,
    io:format("depcache data_table words=~p bytes=~p entries=~p memory_max_mb=~p~n",
              [Words, Words * 8, Size, MaxMb]);
run(_Node, Cmd, _Args) ->
    io:format("unknown cmd: ~s~n", [Cmd]),
    halt(2).
