%% The deployment pins one externally signed, private plan per projector.
%% Neither the signed bytes nor a bearer capability enter a timer message.
-module(msg_journal_projection_plan).
-include_lib("kernel/include/file.hrl").
-export([run/3, verify/4, preflight/0]).

%% Read-only snapshot. Do not call the signer or install a grant here.
preflight() ->
    try
        {ok, {_, Pub} = Root} = application:get_env(imboy_journal, projection_authority),
        {ok, #{member_pins := Pins, recovery_keys := Keys, inventory_signature := Sig}} =
            application:get_env(imboy, projection_supply),
        {ok, Inventory} = msg_journal_projection_supply:verify_inventory(Root, Pins, Keys, Sig),
        {ok, #{file := Path, sha256 := Digest} = Pin} = application:get_env(imboy, projection_plan),
        2 = map_size(Pin),
        {{C, _} = K, _, #{instance := Instance}, _} = verify(
            read(Path), Digest, {Root, Inventory}, Pub
        ),
        true = lists:member(K, Keys),
        Pid = whereis(msg_journal_projector),
        #{
            managed := true,
            callback_is_owned := true,
            halted := false,
            instance := Instance,
            consumer_id := C
        } = gen_server:call(Pid, status),
        Pid = whereis(msg_journal_projector),
        {ok, #{inventory_sha256 => Inventory, plan_sha256 => Digest}}
    catch
        _:_ -> {error, unconfirmed_plan}
    end.

run({_, Pub} = Root, {Pin, Inventory}, Action) ->
    try
        true = self() =:= whereis(msg_journal_projection_supply),
        {ok, Pin} = application:get_env(imboy, projection_plan),
        #{file := Path, sha256 := Digest} = Pin,
        {ok, Inventory} = msg_journal_projection_supply:preflight(),
        {ok, #{recovery_keys := Keys}} = application:get_env(imboy, projection_supply),
        {K, Prev, Next, TTL} = verify(read(Path), Digest, {Root, Inventory}, Pub),
        true = lists:member(K, Keys),
        Result =
            case Action of
                install -> msg_journal_grant_coordinator:install(K, Prev, Next, TTL);
                renew -> msg_journal_grant_coordinator:renew(K, Next, TTL)
            end,
        case Result of
            ok -> {ok, max(1, TTL div 3)};
            {error, projector_identity_mismatch} -> identity_mismatch;
            _ -> unavailable
        end
    catch
        _:_ -> unavailable
    end.

read(Path) ->
    absolute = filename:pathtype(Path),
    {ok, #file_info{type = regular, inode = Id}} = file:read_link_info(Path),
    {ok, F} = file:open(Path, [raw, binary, read]),
    try
        {ok, #file_info{type = regular, inode = Id, links = 1, size = N, mode = M}} = file:read_file_info(
            F
        ),
        true = N > 64 andalso N =< 16384,
        0 = M band 8#177,
        {ok, <<B:N/binary>>} = file:read(F, N + 1),
        B
    after
        file:close(F)
    end.

verify(<<Sig:64/binary, 131, 104, 6, _/binary>> = File, Digest, {{_, Pub} = Root, Inventory}, Pub) ->
    Digest = crypto:hash(sha256, File),
    <<_:64/binary, Payload/binary>> = File,
    true = crypto:verify(eddsa, none, Payload, Sig, [Pub, ed25519]),
    {imboy_plan_v1, Inventory, K, Prev, Next, TTL} = binary_to_term(Payload, [safe]),
    Payload = term_to_binary({imboy_plan_v1, Inventory, K, Prev, Next, TTL}, [deterministic]),
    true = is_integer(TTL) andalso TTL > 0 andalso TTL =< 3600000,
    E = identity(Next, Root),
    case Prev of
        none ->
            ok;
        _ ->
            E = identity(Prev, Root) + 1,
            true = maps:get(capability, Prev) =/= maps:get(capability, Next),
            true = maps:get(handoff, Prev) =/= maps:get(handoff, Next)
    end,
    {K, Prev, Next, TTL}.

identity(
    #{instance := I, epoch := E, handoff := H, authority := Root, capability := Cap} = M, Root
) when
    map_size(M) =:= 5,
    is_binary(I),
    byte_size(I) > 0,
    byte_size(I) =< 128,
    is_binary(H),
    byte_size(H) > 0,
    byte_size(H) =< 128,
    is_integer(E),
    E > 0,
    E < 1 bsl 63,
    is_binary(Cap),
    byte_size(Cap) >= 32
->
    E.
