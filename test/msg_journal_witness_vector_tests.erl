%% Known-answer vector tying the Erlang imboy-terminal-v1 statement produced by
%% the pinned v66 decision machine to the SQL fn_witness_quorum message and the
%% C verifier. The same hex constants are embedded in
%% scripts/ops/migration/witness/vector_check.sql; scripts/ci/pg30-v53/
%% test_witness_vector.py fails when the two copies drift.
-module(msg_journal_witness_vector_tests).
-include_lib("eunit/include/eunit.hrl").

-define(AUTHORITY, "ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf").
-define(SEED_A, "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60").
-define(SEED_B, "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb").
-define(PUB_A, "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a").
-define(PUB_B, "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c").
-define(HASH, "69b72fe8e1042a6d00ae89defbff590a69e5dc5347bc4f2cc8b666912dd96ec2").
-define(MSG,
    "696d626f792d7465726d696e616c2d7631ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf706733302d766563746f7200706172742d3100696e73742d3100000000000000000768616e646f66662d31006465636973696f6e2d31000000018bcfe5680069b72fe8e1042a6d00ae89defbff590a69e5dc5347bc4f2cc8b666912dd96ec2000000000000000100000000000000010000000000000000"
).
-define(SIG_A,
    "2463ef8f01d59015900b801d980b923d678f6f7b3d868d0f7f2b6a5eb70aa91593085c97eb27cebdd3b1d339a772a2ab18e323c82a304b7744b0d4bbbdb7e00c"
).
-define(SIG_B,
    "09f07a2f6101bd14441d926792cce7964b81bd996efeec122c50e01a1bb30d67eb9834312cb96612d1f5a59c4521e0a77ff9d7f8b514c138af3cbebbf1246b00"
).

hex(Text) -> binary:decode_hex(list_to_binary(Text)).

%% One terminal publication in the v66 state shape; attestation/3 is the exact
%% function that signs members answer with.
vector_state() ->
    K = {<<"pg30-vector">>, <<"part-1">>},
    A = {<<"inst-1">>, 7, <<"handoff-1">>},
    Slot = {<<"decision-1">>, 1700000000000, 1, 1, hex(?HASH)},
    S = #{
        projection_authority => {{<<"pg30-vector">>, <<"t">>, <<"l">>}, hex(?AUTHORITY)},
        projection_terminal_v1 => #{K => {terminal, A, Slot, 0}}
    },
    {K, S}.

statement_test() ->
    {K, S} = vector_state(),
    ?assertEqual(hex(?MSG), imboy_journal_decision_v66:attestation(K, terminal, S)),
    ?assertEqual(168, byte_size(hex(?MSG))),
    %% The SQL side (fn_witness_quorum) concatenates textsend + NUL + int8send.
    ?assertEqual(hex(?MSG), sql_message(K, {<<"inst-1">>, 7, <<"handoff-1">>}, 0)).

signature_test() ->
    Msg = hex(?MSG),
    SigA = crypto:sign(eddsa, none, Msg, [hex(?SEED_A), ed25519]),
    SigB = crypto:sign(eddsa, none, Msg, [hex(?SEED_B), ed25519]),
    ?assertEqual(hex(?SIG_A), SigA),
    ?assertEqual(hex(?SIG_B), SigB),
    ?assert(crypto:verify(eddsa, none, Msg, SigA, [hex(?PUB_A), ed25519])),
    ?assert(crypto:verify(eddsa, none, Msg, SigB, [hex(?PUB_B), ed25519])),
    ?assertNot(crypto:verify(eddsa, none, Msg, SigA, [hex(?PUB_B), ed25519])).

tamper_test() ->
    Msg = hex(?MSG),
    SigA = hex(?SIG_A),
    <<First, Rest/binary>> = SigA,
    ?assertNot(
        crypto:verify(eddsa, none, Msg, <<(First bxor 1), Rest/binary>>, [hex(?PUB_A), ed25519])
    ),
    ?assertNot(crypto:verify(eddsa, none, <<Msg/binary, 0>>, SigA, [hex(?PUB_A), ed25519])).

sql_message({C, P}, {Actor, G, Tag}, U) ->
    <<"imboy-terminal-v1", (hex(?AUTHORITY))/binary, C/binary, 0, P/binary, 0, Actor/binary, 0,
        G:64, Tag/binary, 0, "decision-1", 0, 1700000000000:64, (hex(?HASH))/binary, 1:64, 1:64,
        U:64/signed>>.
