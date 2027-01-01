-module(enterprise_group_system_mutation_recovery).
-moduledoc "Bounded independent recovery for persisted OA system membership receipts.".
-behaviour(gen_server).
-export([start_link/0,init/1,handle_call/3,handle_cast/2,handle_info/2]).
start_link()->gen_server:start_link({local,?MODULE},?MODULE,[],[]).
init([])->{ok,<<>>,5000}.
handle_call(_,_,Cursor)->{reply,{error,unsupported_call},Cursor,5000}.
handle_cast(_,Cursor)->{noreply,Cursor,5000}.
handle_info(timeout,Cursor)->
    case application:get_env(imboy,journal_lease_tenant) of
        {ok,{dedicated,Tenant}} when is_binary(Tenant),byte_size(Tenant)>0->
            case enterprise_group_system_mutation_finalize:recover_page(Cursor,1000) of
                {ok,<<>>,[]}->{noreply,<<>>,5000};
                {ok,Next,_}->{noreply,Next,100};
                _->{noreply,Cursor,5000}
            end;
        _->{noreply,<<>>,5000}
    end;
handle_info(_,Cursor)->{noreply,Cursor,5000}.
