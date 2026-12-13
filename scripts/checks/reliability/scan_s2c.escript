#!/usr/bin/env escript
%%! +S 2
-mode(compile).
%% Inspect tracked production .erl sources with OTP syntax_tools. Discover callers
%% of action-forwarding helpers until no new (M,F,A,action argument) is found.
main([Arg]) ->
    Root = filename:absname(Arg),
    Files = filelib:fold_files(filename:join(Root, "src"), ".*\\.erl$", true,
                               fun(F, Acc) -> [F|Acc] end, []),
    Scanned = lists:flatmap(fun(F) -> scan_file(Root, F) end, Files),
    {Calls, Seeds} = lists:partition(fun(X) -> element(1, X) =:= call end, Scanned),
    Sinks = [{{msg_s2c_ds,send,7},3}, {{msg_s2c_ds,send_tx,6},4}, {{msg_s2c_ds,send_tx,7},4},
             {{message_ds,assemble_s2c,3},2}, {{msg_s2c_ds,write_msg,8},7},
             {{msg_s2c_ds,write_msg,9},7}],
    Found = follow(Sinks, [], Calls, Seeds),
    lists:foreach(fun({_, Site, Line, Value}) ->
        io:format("~ts\t~B\t~ts~n", [Site,Line,Value]) end,
        lists:usort([X || X <- Found, element(1, X) =/= forward]));
main(_) -> halt(2).

scan_file(Root, F) ->
    Mod = list_to_atom(filename:basename(F, ".erl")),
    Rel = filename:join(lists:nthtail(length(filename:split(Root)), filename:split(F))),
    {ok, Syntax} = epp_dodger:parse_file(F),
    %% Some SQL binaries parse only after preprocessing; retry the compiler parser.
    Forms = case lists:any(fun(T) -> erl_syntax:type(T) =:= error_marker end, Syntax) of
        false -> [form(T) || T <- Syntax];
        true ->
            {ok, Parsed} = epp:parse_file(F, [filename:join(Root,"include")], []),
            Parsed
    end,
    lists:flatmap(fun(T) ->
        case T of
            {function, _, Fn, Ar, Cs} ->
                lists:flatmap(fun({clause, _, Args, Guards, Body}) ->
                    Site = lists:flatten(io_lib:format("~ts#~s/~B", [Rel,Fn,Ar])),
                    Initial = lists:foldl(fun
                        ({match,_,Literal,{var,_,K}}, Bs) -> Bs#{K => Literal};
                        ({match,_,{var,_,K},Literal}, Bs) -> Bs#{K => Literal};
                        (_, Bs) -> Bs end, #{}, Args),
                    Contexts = case [{V,Names} || {var,_,V}=K <- Args,
                                        Names <- [guarded_actions(K,Guards)], Names =/= []] of
                        [{Var,Names}] -> [Initial#{Var => erl_parse:abstract(B)} || B <- Names];
                        _ -> [Initial]
                    end,
                    inbound(Mod, Fn, Args, Guards, Site) ++ lists:flatmap(fun(Bs) ->
                        collect(Body,{Mod,{Mod,Fn,Ar},Args,Bs,Site})
                    end,Contexts)
                end, Cs);
            {error,_} -> [{fact, Rel, 0, <<"UNRESOLVED:parse-error">>}];
            _ -> []
        end
    end, Forms).

form(T) ->
    case erl_syntax:type(T) of
        function -> erl_syntax:revert(T);
        error_marker -> {error,parse};
        _ -> skip
    end.

inbound(msg_s2c_logic, s2c, [A|_], Guards, Site) ->
    Key = case A of {match,_,L,{var,_,_}} -> L; _ -> A end,
    case literal(Key) of
        undefined -> [{fact,Site,element(2,A),V} || V <- guarded_actions(Key, Guards)];
        V -> [{fact,Site,element(2,A),V}]
    end;
inbound(msg_journal_s2c_notice, owns_action, [Action], _, Site) ->
    action_fact(Action, Site);
inbound(message_router_logic, journal_s2c_delete, [Action], _, Site) ->
    action_fact(Action, Site);
inbound(_,_,_,_,_) -> [].

action_fact(Action, Site) ->
    case literal(Action) of
        undefined -> [];
        Value -> [{fact,Site,element(2,Action),<<"DURABLE:",Value/binary>>}]
    end.

%% Every alternative must bind the same formal to a literal wire action.
guarded_actions({var,_,Name}, Guards) when Guards =/= [] ->
    Values = [literal(Value) || [{op,_,'=:=',{var,_,V},Value}] <- Guards, V =:= Name],
    case length(Values) =:= length(Guards) andalso not lists:member(undefined, Values) of
        true -> Values;
        false -> []
    end;
guarded_actions(_,_) -> [].

collect([], _) -> [];
collect([E|Tail], {M,F,Args,Binds,Site} = C) ->
    Next = case E of {match,_,{var,_,K},V} -> Binds#{K => V}; _ -> Binds end,
    collect(E,C) ++ collect(Tail,{M,F,Args,Next,Site});
collect(T, C) when is_tuple(T) ->
    matches(T,C) ++ collect(tuple_to_list(T), C);
collect(_, _) -> [].

matches({call,N,{atom,_,F},Args}, C = {M,_,_,_,_}) -> emit(M,F,Args,N,C);
matches({call,N,{remote,_,{atom,_,M},{atom,_,F}},Args}, C) -> emit(M,F,Args,N,C);
matches({map,N,Fields}, C) when is_list(Fields) ->
    Values = maps:from_list([{literal(K),V} || {map_field_assoc,_,K,V} <- Fields]),
    case {literal(maps:get(<<"type">>,Values,none)), maps:find(<<"action">>,Values)} of
        {<<"S2C">>,{ok,V}} -> [resolve(V,N,C)];
        _ -> []
    end;
matches(_,_) -> [].

emit(M,F,Args,N,C) ->
    Call = {call,{M,F,length(Args)},Args,N,C},
    case {M,F,Args} of
        {message_ds,assemble_msg,[Type,_,_,_,_,_,Action,_]} ->
            case literal(Type) of <<"S2C">> -> [resolve(Action,N,C), Call]; _ -> [Call] end;
        _ -> [Call]
    end.

follow(Pending, Seen, Calls, Rows) ->
    New = lists:usort(Pending ++ [P || {forward,P,_,_} <- Rows]) -- Seen,
    case New of
        [] ->
            Missing = [{fact,Site,N,<<"UNRESOLVED:external action parameter">>}
                       || {forward,{MFA,_},N,Site} <- Rows,
                          not lists:keymember(MFA,2,Calls)],
            Missing ++ Rows;
        _ ->
            Add = [resolve_call(Sig, I, Args, N, C) || {Sig,I} <- New,
                    {call,Dest,Args,N,C} <- Calls, Dest =:= Sig],
            follow([], Seen ++ New, Calls, Add ++ Rows)
    end.

resolve_call(Sig, I, Args, N, C) ->
    case resolve(lists:nth(I,Args),N,C) of
        {fact,Site,Line,<<"UNRESOLVED:",Expr/binary>>}
          when I =:= 1, (Sig =:= {msg_s2c_logic,s2c,4}
                          orelse Sig =:= {msg_journal_s2c_delete,handle,4}) ->
            {fact,Site,Line,<<"INBOUND:",Expr/binary>>};
        Row -> Row
    end.

resolve({var,_,V} = Var, N, {_, MFA, Formals, Binds, Site} = C) ->
    case maps:find(V,Binds) of
        {ok,B} -> resolve(B,N,C);
        error ->
            case [I || {{var,_,Name},I} <- lists:zip(Formals,lists:seq(1,length(Formals))), Name =:= V] of
                [I] -> {forward,{MFA,I},N,Site};
                _ -> unresolved(Var,N,Site)
            end
    end;
resolve(Node,N,{_,_,_,_,Site}) ->
    case literal(Node) of undefined -> unresolved(Node,N,Site); V -> {fact,Site,N,V} end.

literal(Node) ->
    try erl_parse:normalise(Node) of B when is_binary(B) -> B; _ -> undefined
    catch _:_ -> undefined end.

unresolved(Node,N,Site) ->
    Text = try iolist_to_binary(erl_pp:expr(Node)) catch _:_ -> <<"expression">> end,
    Flat = re:replace(Text, "[\\t\\r\\n]+", " ", [global,{return,binary}]),
    {fact,Site,N,<<"UNRESOLVED:",Flat/binary>>}.
