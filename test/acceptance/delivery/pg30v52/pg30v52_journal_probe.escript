#!/usr/bin/env escript
%% pg30v52_journal_probe.escript — read-only node probe for PG30 V5.2 controller.
%% Output is TSV (scalar protocol data only; no tokens, cookies or secrets).
%%
%% Usage:
%%   escript pg30v52_journal_probe.escript <node> <cookie> partitions
%%   escript pg30v52_journal_probe.escript <node> <cookie> leases <role:uid:did> ...
%%   escript pg30v52_journal_probe.escript <node> <cookie> projector
%%   escript pg30v52_journal_probe.escript <node> <cookie> release_source_head|release_pair
-include_lib("kernel/include/file.hrl").

main([NodeStr, CookieStr, "partitions" | _]) ->
    with_node(NodeStr, CookieStr, fun(Node) -> print_partitions(Node) end);
main([NodeStr, CookieStr, "projector" | _]) ->
    with_node(NodeStr, CookieStr, fun(Node) -> print_projector(Node) end);
main([NodeStr, CookieStr, "db_identity"]) ->
    with_node(NodeStr, CookieStr, fun print_db_identity/1);
main([NodeStr, CookieStr, "release_pair"]) ->
    with_node(NodeStr, CookieStr, fun print_release_pair/1);
main([NodeStr, CookieStr, "release_source_head"]) ->
    with_node(NodeStr, CookieStr, fun print_release_source_head/1);
main([NodeStr, CookieStr, "beam_hash" | Modules]) ->
    with_node(NodeStr, CookieStr, fun(Node) -> [print_beam_hash(Node, M) || M <- Modules], ok end);
main([NodeStr, CookieStr, "leases" | Specs]) ->
    with_node(NodeStr, CookieStr, fun(Node) -> [print_leases(Node, S) || S <- Specs], ok end);
main(_) ->
    io:format(standard_error, "usage: probe <node> <cookie> partitions|projector|leases|db_identity|beam_hash|release_source_head|release_pair ...~n", []),
    halt(2).

with_node(NodeStr, CookieStr, Fun) ->
    Self = "a5jprobe_" ++ os:getpid() ++ "@127.0.0.1",
    {ok, _} = net_kernel:start([list_to_atom(Self), longnames]),
    erlang:set_cookie(node(), list_to_atom(CookieStr)),
    Node = list_to_atom(NodeStr),
    case net_adm:ping(Node) of
        pong -> Fun(Node), halt(0);
        pang ->
            io:format(standard_error, "NODE_UNREACHABLE ~s~n", [NodeStr]),
            halt(3)
    end.

%% Read through the candidate application pool; print only evidence scalars.
print_db_identity(Node) ->
    Query = <<"SELECT system_identifier::text AS id, current_database() AS db FROM pg_control_system()">>,
    case rpc:call(Node, elib_pg, query_ro, [Query, []], 7000) of
        {ok, [#{<<"id">> := Id, <<"db">> := Db}]} when is_binary(Id), is_binary(Db) ->
            io:format("DB_IDENTITY\t~ts\t~ts~n", [Id, Db]);
        _ ->
            io:format(standard_error, "DB_IDENTITY_UNAVAILABLE~n", []),
            halt(5)
    end.

%% Fixed release-relative names only. The controller compares all four digests.
print_release_pair(Node) ->
    Root = rpc:call(Node, code, root_dir, [], 3000),
    absolute = filename:pathtype(Root),
    Files = [{"etc", "wip398.json"}, {"delivery-build", "source.txt"},
             {"delivery-build", "slot.json"}, {".", "BUILD_FILES.sha256"}],
    try [pair_file_digest(Node, filename:join(Root, Dir), Name) || {Dir, Name} <- Files] of
        Hashes -> io:format("RELEASE_PAIR~c~s~n", [9, lists:join(9, Hashes)])
    catch
        error:_ ->
            io:format(standard_error, "RELEASE_PAIR_UNAVAILABLE~n", []),
            halt(4)
    end.

pair_file_digest(Node, Dir, Name) ->
    {ok, #file_info{type = directory}} = rpc:call(Node, file, read_link_info, [Dir], 3000),
    Path = filename:join(Dir, Name),
    {ok, #file_info{type = regular, size = Size}} = rpc:call(Node, file, read_link_info, [Path], 3000),
    true = Size > 0 andalso Size =< 16777216,
    {ok, Bytes} = rpc:call(Node, file, read_file, [Path], 3000),
    Size = byte_size(Bytes),
    binary:encode_hex(crypto:hash(sha256, Bytes), lowercase).

%% The deploy wrapper writes precisely "<40 hex>\n" at this fixed release path.
%% Do not accept an arbitrary argument, symlink, config path or arbitrary output.
print_release_source_head(Node) ->
    case rpc:call(Node, code, root_dir, [], 3000) of
        Root when is_list(Root) ->
            Etc = filename:join(Root, "etc"),
            Path = filename:join(Etc, "source-head"),
            case {filename:pathtype(Root),
                  rpc:call(Node, file, read_link_info, [Etc], 3000),
                  rpc:call(Node, file, read_link_info, [Path], 3000)} of
                {absolute, {ok, #file_info{type = directory}},
                 {ok, #file_info{type = regular, size = 41}}} ->
                    case rpc:call(Node, file, read_file, [Path], 3000) of
                        {ok, <<Head:40/binary, $\n>>} ->
                            case re:run(Head, <<"^[0-9a-f]{40}$">>, [{capture, none}]) of
                                match -> io:format("RELEASE_SOURCE_HEAD\t~ts~n", [Head]), ok;
                                nomatch -> release_source_head_failed()
                            end;
                        _ ->
                            release_source_head_failed()
                    end;
                _ ->
                    release_source_head_failed()
            end;
        _ ->
            release_source_head_failed()
    end.

release_source_head_failed() ->
    io:format(standard_error, "RELEASE_SOURCE_HEAD_UNAVAILABLE~n", []),
    halt(7).

print_beam_hash(Node, Name) ->
    Mod = list_to_atom(Name),
    case rpc:call(Node, code, get_object_code, [Mod], 5000) of
        {Mod, Bin, _} when is_binary(Bin) ->
            case {beam_lib:md5(Bin), rpc:call(Node, Mod, module_info, [md5], 5000)} of
                {{ok, {Mod, Md5}}, Md5} ->
                    Hash = string:lowercase(binary_to_list(binary:encode_hex(crypto:hash(sha256, Bin)))),
                    io:format("BEAM_SHA256\t~s\t~s~n", [Name, Hash]);
                _ ->
                    io:format(standard_error, "BEAM_LOADED_CODE_DIFFERS ~s~n", [Name]),
                    halt(6)
            end;
        _ ->
            io:format(standard_error, "BEAM_HASH_UNAVAILABLE ~s~n", [Name]),
            halt(6)
    end.

print_partitions(Node) ->
    case rpc:call(Node, imboy_journal, list_partitions, [], 5000) of
        {ok, {{_Index, _Term}, Partitions}, _Server} when is_list(Partitions) ->
            print_parts(Partitions);
        {ok, {_Index, Partitions}} when is_list(Partitions) ->
            print_parts(Partitions);
        {ok, Partitions} when is_list(Partitions) ->
            print_parts(Partitions);
        Other ->
            io:format("PARTITIONS_ERROR\t~p~n", [Other]),
            halt(4)
    end.

print_parts([]) -> ok;
print_parts([{Partition, HighSeq} | Rest]) when is_binary(Partition), is_integer(HighSeq) ->
    io:format("PARTITION\t~ts\t~B~n", [Partition, HighSeq]),
    print_parts(Rest);
print_parts([{Partition, _Index, _Term, HighSeq} | Rest]) when is_binary(Partition), is_integer(HighSeq) ->
    io:format("PARTITION\t~ts\t~B~n", [Partition, HighSeq]),
    print_parts(Rest);
print_parts([Other | Rest]) ->
    io:format("PARTITION_UNKNOWN\t~p~n", [Other]),
    print_parts(Rest).

print_projector(Node) ->
    case rpc:call(Node, msg_journal_projector, status, [], 5000) of
        Map when is_map(Map) ->
            io:format(
                "PROJECTOR\trunning=~p\thalted=~p\tconsumer=~ts\tpartitions=~p\tprojected_batches=~p\tlast_error=~p~n",
                [
                    maps:get(running, Map, undefined),
                    maps:get(halted, Map, undefined),
                    maps:get(consumer_id, Map, <<>>),
                    maps:get(partition_cursor, Map, undefined),
                    maps:get(projected_batches, Map, undefined),
                    maps:get(last_error, Map, undefined)
                ]
            ),
            ok;
        Other ->
            io:format("PROJECTOR_ERROR\t~p~n", [Other]),
            halt(4)
    end.

print_leases(Node, Spec) ->
    case string:split(Spec, ":", all) of
        [Role, UidStr, DidStr] ->
            Uid = list_to_integer(UidStr),
            DidBin = list_to_binary(DidStr),
            Now = rpc:call(Node, erlang, system_time, [millisecond], 3000),
            case rpc:call(Node, imboy_syn, list_by_uid, [Uid], 3000) of
                Sessions when is_list(Sessions) ->
                    Matching = [P || {P, {_DT, D}} <- Sessions, D =:= DidBin],
                    [print_session(Node, Role, Uid, DidStr, P, Now) || P <- Matching],
                    case Matching of
                        [] ->
                            io:format("SESSION\t~s\t~s\t~s\tNONE\tfalse\t0\t0\t0\t0\t~p\t~s~n",
                                [Role, UidStr, DidStr, Now, ""]),
                            ok;
                        _ ->
                            ok
                    end;
                Other ->
                    io:format("LEASE_ERROR\t~s\t~p~n", [Role, Other]),
                    ok
            end;
        _ ->
            io:format("LEASE_BAD_SPEC\t~s~n", [Spec]),
            ok
    end.

print_session(Node, Role, Uid, DidStr, Pid, Now) ->
    StateR = rpc:call(Node, sys, get_state, [Pid, 1500], 2500),
    Restricted = find_flag(StateR, journal_restricted) =:= true,
    {Issued, Expires, LeaseOk} =
        case find_lease(StateR) of
            {Claims, _Sig} when is_map(Claims) ->
                Proof = maps:get(proof, Claims, #{}),
                {maps:get(issued_at_ms, Proof, 0), maps:get(expires_at_ms, Proof, 0), true};
            _ ->
                {0, 0, false}
        end,
    {RemainingS, PeerInfo} =
        case Issued > 0 of
            true ->
                Rem = max(0, (Expires - Now) div 1000),
                Peers = peer_leases(Node, Pid, Now),
                {Rem, Peers};
            false ->
                {0, ""}
        end,
    %% pid_to_list on its owner uses a stable local representation across probes.
    StablePid = rpc:call(Node, erlang, pid_to_list, [Pid], 1500),
    case is_list(StablePid) of
        true ->
            io:format(
                "SESSION\t~s\t~s\t~s\t~s\t~p\t~B\t~B\t~p\t~B\t~p\t~ts~n",
                [Role, integer_to_list(Uid), DidStr, StablePid, LeaseOk, Issued, Expires, Restricted, RemainingS, Now, PeerInfo]
            );
        false ->
            io:format("LEASE_ERROR\t~s\tpid_unavailable~n", [Role])
    end.

peer_leases(Node, Pid, Now) ->
    case rpc:call(Node, erlang, process_info, [Pid, dictionary], 1500) of
        {dictionary, Dict} ->
            Entries = lists:foldl(
                fun({K, V}, Acc) ->
                    case K of
                        {msg_journal_c2c_lease_cache, c2c_peer_lease, Peer} ->
                            case normalize_lease(V) of
                                {I, E} ->
                                    Rem = max(0, (E - Now) div 1000),
                                    [io_lib:format("peer=~B,issued=~B,expires=~B,remaining_s=~B", [Peer, I, E, Rem]) | Acc];
                                _ ->
                                    Acc
                            end;
                        _ ->
                            Acc
                    end
                end,
                [],
                Dict
            ),
            case Entries of
                [] -> "";
                _ -> lists:flatten(lists:join("|", lists:reverse(Entries)))
            end;
        _ ->
            ""
    end.

find_lease(M) when is_map(M) ->
    case maps:find(journal_session_lease, M) of
        {ok, {Claims, _Sig} = V} when is_map(Claims) -> V;
        _ ->
            lists:foldl(fun(K, Acc) -> case Acc of none -> find_lease(maps:get(K, M)); _ -> Acc end end,
                        none, maps:keys(M))
    end;
find_lease(T) when is_tuple(T) -> find_lease(tuple_to_list(T));
find_lease([H | T]) -> case find_lease(H) of none -> find_lease(T); X -> X end;
find_lease(_) -> none.

find_flag(M, Key) when is_map(M) ->
    case maps:find(Key, M) of
        {ok, V} -> V;
        error ->
            lists:foldl(fun(K, Acc) -> case Acc of none -> find_flag(maps:get(K, M), Key); _ -> Acc end end,
                        none, maps:keys(M))
    end;
find_flag(T, Key) when is_tuple(T) -> find_flag(tuple_to_list(T), Key);
find_flag([H | T], Key) -> case find_flag(H, Key) of none -> find_flag(T, Key); X -> X end;
find_flag(_, _) -> none.

normalize_lease({Claims, _Sig}) when is_map(Claims) ->
    Proof = maps:get(proof, Claims, #{}),
    {maps:get(issued_at_ms, Proof, 0), maps:get(expires_at_ms, Proof, 0)};
normalize_lease({lease_issuer, _}) ->
    {0, 0};
normalize_lease(_) ->
    undefined.
