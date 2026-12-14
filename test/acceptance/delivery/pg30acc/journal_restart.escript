#!/usr/bin/env escript
%%! -name pg30jr@127.0.0.1
%% pg30acc journal_restart.escript — 场景 B：对运行中节点做 imboy_journal 应用级重启。
%% Ra server 停止→重启 = 从 WAL+快照重放恢复；期间 backend VM 与其余应用不受影响。
%% 用法: escript journal_restart.escript <node如 imboy-acc@127.0.0.1> <cookie> [stop|restart|status]
main([NodeName, Cookie, Action]) ->
    Node = list_to_atom(NodeName),
    erlang:set_cookie(node(), list_to_atom(Cookie)),
    case net_adm:ping(Node) of
        pong -> ok;
        pang -> io:format("ERROR: node ~p unreachable~n", [Node]), halt(2)
    end,
    case Action of
        "status" ->
            R = rpc:call(Node, imboy_journal_cluster, status, []),
            io:format("~p~n", [R]);
        "stop" ->
            R = rpc:call(Node, application, stop, [imboy_journal]),
            io:format("stop=~p~n", [R]);
        "restart" ->
            R1 = rpc:call(Node, application, stop, [imboy_journal]),
            timer:sleep(3000),
            R2 = rpc:call(Node, application, ensure_all_started, [imboy_journal]),
            S = rpc:call(Node, imboy_journal_cluster, status, []),
            io:format("stop=~p~nrestart=~p~nstatus=~p~n", [R1, R2, S]);
        _ ->
            io:format("usage: journal_restart.escript <node> <cookie> [stop|restart|status]~n"),
            halt(1)
    end;
main(_) ->
    io:format("usage: journal_restart.escript <node> <cookie> [stop|restart|status]~n"),
    halt(1).
