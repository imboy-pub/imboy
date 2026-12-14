-module(journal_fence_fake).
%%%
% Test support: a stand-in for imboy_journal:set_lease_fence/4 that keeps the
% real CAS semantics (imboy_journal_lease:publish/4, the function the WAL
% machine applies) over a table shared by every process of the test. Lets a
% suite assert which fence a code path landed without a Journal, and observe
% each publish from inside the code path (e.g. what PostgreSQL shows at that
% moment from another connection).
%%%

-export([install/0, uninstall/0, fences/0, fence/1, calls/0, observe/1, fail_with/1]).

-spec install() -> ok.
install() ->
    case ets:info(?MODULE) of
        undefined -> ok;
        _ -> ets:delete(?MODULE)
    end,
    ?MODULE = ets:new(?MODULE, [named_table, public, set]),
    %% The WAL machine's state, in the shape publish/4 reads and returns it.
    true = ets:insert(?MODULE, {machine_state, #{}}),
    %% passthrough: suites that run with the application up keep every other
    %% imboy_journal function (the projector, the WAL owner) on the real one.
    ok = meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    meck:expect(imboy_journal, set_lease_fence, fun publish/4),
    ok.

-spec uninstall() -> ok.
uninstall() ->
    meck:unload(imboy_journal),
    case ets:info(?MODULE) of
        undefined ->
            ok;
        _ ->
            ets:delete(?MODULE),
            ok
    end.

%% Every fence of the test: Key => {Version, Status}.
-spec fences() -> map().
fences() ->
    [{machine_state, State}] = ets:lookup(?MODULE, machine_state),
    maps:get(lease_fences, State, #{}).

-spec fence(term()) -> {pos_integer(), active | revoked} | none.
fence(Key) ->
    maps:get(Key, fences(), none).

%% Number of set_lease_fence calls the code under test made so far.
-spec calls() -> non_neg_integer().
calls() ->
    case ets:lookup(?MODULE, calls) of
        [{calls, N}] -> N;
        [] -> 0
    end.

%% Fun(Key, Version, Status, Reply) runs inside the code path after every
%% publish, before the reply is returned.
-spec observe(fun((term(), pos_integer(), active | revoked, ok | {error, atom()}) -> any())) -> ok.
observe(Fun) ->
    true = ets:insert(?MODULE, {observer, Fun}),
    ok.

%% Make every publish return Term as the Journal would (e.g.
%% {error, {journal_unavailable, down}}); none restores the CAS behaviour.
-spec fail_with(term() | none) -> ok.
fail_with(none) ->
    true = ets:delete(?MODULE, failure),
    ok;
fail_with(Term) ->
    true = ets:insert(?MODULE, {failure, Term}),
    ok.

publish(Key, Version, Status, Timeout) ->
    %% Every attempt counts, also one made to fail.
    _ = ets:update_counter(?MODULE, calls, {2, 1}, {calls, 0}),
    case ets:lookup(?MODULE, failure) of
        [{failure, Failure}] -> Failure;
        [] -> land(Key, Version, Status, Timeout)
    end.

land(Key, Version, Status, _Timeout) ->
    [{machine_state, State}] = ets:lookup(?MODULE, machine_state),
    {State1, Reply} = imboy_journal_lease:publish(Key, Version, Status, State),
    true = ets:insert(?MODULE, {machine_state, State1}),
    case ets:lookup(?MODULE, observer) of
        [{observer, Observer}] -> Observer(Key, Version, Status, Reply);
        [] -> ok
    end,
    {ok, Reply, leader}.
