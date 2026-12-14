#!/usr/bin/env escript
%%! -name pg30mint@127.0.0.1
%% pg30acc mint_token.escript — 在运行节点上铸 did 绑定 JWT（journal 会话面要求非空 did）。
%% 用法: escript mint_token.escript <node> <cookie> <uid> <did>   # stdout=JWT
main([NodeName, Cookie, UidStr, DidStr]) ->
    Node = list_to_atom(NodeName),
    erlang:set_cookie(node(), list_to_atom(Cookie)),
    case net_adm:ping(Node) of
        pong -> ok;
        pang -> io:format(standard_error, "ERROR: node ~p unreachable~n", [Node]), halt(2)
    end,
    Uid = list_to_integer(UidStr),
    Did = list_to_binary(DidStr),
    case rpc:call(Node, token_ds, encrypt_token, [Uid, Did]) of
        Token when is_binary(Token) -> io:format("~ts~n", [Token]);
        {badrpc, Reason} ->
            io:format(standard_error, "ERROR: badrpc ~p~n", [Reason]), halt(3);
        Other ->
            io:format(standard_error, "ERROR: unexpected ~p~n", [Other]), halt(4)
    end.
