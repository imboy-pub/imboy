-module(resource_receipt_race_fixture).
-export([run/4]).
-include_lib("eunit/include/eunit.hrl").

%% All DB calls pass through unchanged. Only the exact pair of real absent
%% lookups is held so the second caller must reach the existing-row
%% transaction branch. No synthetic receipt or serialized test requests.
run(Uid, Operation, RequestId, Request) ->
    Owner = self(),
    Ref = make_ref(),
    ok = meck:new(resource_create_receipt_repo, [passthrough, no_link]),
    try
        ok = meck:expect(resource_create_receipt_repo, find,
            fun(A, B, C) ->
                Result = meck:passthrough([A, B, C]),
                case {A, B, C} =:= {Uid, Operation, RequestId} of
                    true ->
                        ?assertEqual({error, not_found}, Result),
                        Owner ! {Ref, absent, self()},
                        receive {Ref, release} -> ok
                        after 10000 -> error(receipt_race_release_timeout) end;
                    false -> ok
                end,
                Result
            end),
        ok = meck:expect(resource_create_receipt_repo, placeholder_tx,
            fun(Conn, A, B, C, Digest) ->
                Result = meck:passthrough([Conn, A, B, C, Digest]),
                case {{A, B, C} =:= {Uid, Operation, RequestId}, Result} of
                    {true, {ok, Kind, _}} -> Owner ! {Ref, placeholder, self(), Kind};
                    _ -> ok
                end,
                Result
            end),
        Workers = [spawn_monitor(fun() -> Owner ! {Ref, result, self(), Request()} end)
            || _ <- [1, 2]],
        try
            Deadline = erlang:monotonic_time(millisecond) + 25000,
            lists:foreach(fun({Pid, _}) ->
                receive {Ref, absent, Pid} -> ok
                after left(Deadline) -> error(receipt_race_absent_timeout) end
            end, Workers),
            lists:foreach(fun({Pid, _}) -> Pid ! {Ref, release} end, Workers),
            Outcomes = [receive {Ref, placeholder, Pid, Kind} -> Kind
                after left(Deadline) -> error(receipt_race_placeholder_timeout) end
                || {Pid, _} <- Workers],
            ?assertEqual([existing, inserted], lists:sort(Outcomes)),
            [receive {Ref, result, Pid, Result} -> Result
                after left(Deadline) -> error(receipt_race_result_timeout) end
                || {Pid, _} <- Workers]
        after
            lists:foreach(fun({Pid, Monitor}) ->
                exit(Pid, kill),
                erlang:demonitor(Monitor, [flush])
            end, Workers)
        end
    after
        meck:unload(resource_create_receipt_repo)
    end.

left(Deadline) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).
