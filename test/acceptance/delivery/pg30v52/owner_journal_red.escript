#!/usr/bin/env escript
%%! -noinput +S 2:2
-mode(compile).
%% OWN-09 / OWN-16 baseline. Input: d42b0928:src/imboy_journal_wal_machine.erl.
-define(M, imboy_journal_wal_machine).

main(Args) ->
    try run(Args)
    catch Class:Reason:Stack ->
        io:format(standard_error, "Fixture error: ~p:~P ~P~n", [Class, Reason, 4, Stack, 5]),
        halt(2)
    end.

run([Source]) ->
    {ok, Bytes} = file:read_file(Source),
    <<"A32F55EE44E26AB51DE595A6867F02F73E1428FD738512075581383606BF05AA">> =
        binary:encode_hex(crypto:hash(sha256, Bytes)),
    {ok, ?M, Bin} = compile:noenv_file(Source, [binary, report_errors]),
    {module, ?M} = code:load_binary(?M, Source, Bin),
    C = <<"pg_projector">>,
    P = <<"c2c:owner-test">>,
    S0 = ?M:init(#{name => owner_test, required_consumers => [C, <<"lagging">>]}),
    %% Synthetic partition head; a second consumer holds reclamation at zero.
    S2 = S0#{partition_seq => #{P => 2}},
    %% The old wire format omits the caller. Epochs here are external test
    %% labels, not invented fields in the production state machine.
    DelayedBlue41 = {checkpoint, C, P, 2},
    {S2, {error, unknown_consumer}} = ?M:apply(meta(3), {checkpoint, <<"unknown">>, P, 1}, S2),
    {S2, {error, invalid_checkpoint}} = ?M:apply(meta(4), {checkpoint, C, P, 3}, S2),
    {S3, {ok, checkpointed, 1}, _} = ?M:apply(meta(5), {checkpoint, C, P, 1}, S2),
    1 = maps:get({C, P}, maps:get(checkpoints, S3)),
    io:format("v62 controls OK; green42 checkpoint=1; delayed blue41 legacy request=2~n"),
    case ?M:apply(meta(6), DelayedBlue41, S3) of
        {S3, {error, owner_required}} ->
            io:format("Legacy request rejected; explicit epoch proof still required~n");
        {S4, {ok, checkpointed, 2}, _} ->
            2 = maps:get({C, P}, maps:get(checkpoints, S4)),
            io:format("RED: unfenced legacy checkpoint accepted; checkpoint advanced 1 -> 2~n"),
            halt(1)
    end.

meta(Index) -> #{index => Index, machine_version => 62, system_time => Index * 1000}.
