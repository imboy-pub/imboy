#!/usr/bin/env escript
%%! -noshell +A2
-include_lib("kernel/include/file.hrl").
%% BEAM atom name hard limit is 255 codepoints; valid_node_name/1 restricts the
%% name to ASCII so codepoint count == byte size. Must stay identical to
%% check_node/1 in validate_boot_config.escript.
-define(MAX_NODE_NAME_LEN, 255).
%% journal_node_rekey.escript — IMBOY-PG30-RELEASE-REKEY v5 review-fix edition
%% (task IMBOY-PG30-RELEASE-REKEY-REVIEW-FIX-20261216, agent A2).
%% In-place, metadata-only rekey of a single-member imboy_journal (Ra 3.3.0,
%% wal-v1) data directory to a new Erlang node name. Pure OTP, zero deps.
%%
%% Contract (v5 target contract; A1/A4 build against the same interface):
%%   plan      <dir> <new@host>   read-only report (keeps "old_node:" line);
%%                                 precheck refused -> exit 3
%%   preflight <dir> <new@host>   read-only eligibility gate (every check
%%                                 except lock & liveness: multi-member,
%%                                 unknown format, mixed identity, name
%%                                 validity, same-name, CRC, varlen disk
%%                                 space, unreadable meta.dets, txn state);
%%                                 prints REFUSED: {reason,...} -> exit 3
%%   apply     <dir> <new@host>   transactional rekey; exclusive lock + two-path
%%                                 liveness guard; re-checks all inputs (never
%%                                 trusts an old plan); prints APPLY_OK
%%   verify    <dir> <expected>   read-only FULL gate: config + identity +
%%                                 DETS voted_for + all dat Meta + all dat CRC
%%                                 recomputed (streaming); VERIFY_OK, exit 2 on
%%                                 any failure; refuses to say OK on an
%%                                 incomplete/corrupt txn (prints REKEY_TXN)
%%   resume    <dir>              equivalent to apply: exclusive lock +
%%                                 liveness + binding checks + region restore +
%%                                 idempotent replay; RESUME_OK
%%   reverse-rekey <dir> <old>    apply back to a previous name (identity only)
%%   status    <dir>              read-only: REKEY_TXN=NONE|COMPLETE|
%%                                 INCOMPLETE|CORRUPT plus details incl. lock
%%                                 holder liveness
%% Exit codes: 0 ok | 3 REFUSED | 2 ERROR | 1 CRASH | 9 fault injection
%% (JNR_FAULT_BEFORE / JNR_FAULT_AFTER=<substr> drill gates preserved;
%% gate names: txn_create, tmp_write, dir_sync, txn_restore, txn_commit,
%% config, identity, dat:<rel>[:backup|:verify_input|:pwrite|:recheck|:patch],
%% meta_dets[:insert|:sync]).
%%
%% On-disk contract (<data_dir>/rekey-txn/):
%%   lock                       content "<pid> <proc-start-ident>"
%%   txn-<old>-<new>-<ts>.json  manifest — a REAL JSON OBJECT (UTF-8, written
%%                              with json:encode/1, read with json:decode/1;
%%                              OTP 27+, pure OTP) so the startup guards
%%                              (validate_boot_config.escript, imboy_app) can
%%                              json:decode it directly. String keys:
%%                                "state": "started" | "complete" |
%%                                         "verify_failed"
%%                                         (failure detail in "reason",
%%                                          a ~0p-formatted string; guards
%%                                          accept ONLY state=="complete"
%%                                          and a parseable object as done)
%%                                "uid","old","new": full name@host strings
%%                                "mode": "forward" | "reverse"
%%                                "txn_id": manifest file basename
%%                                "data_dir","cluster","created_at" (ISO8601)
%%                                "steps": object, step name ->
%%                                        "running" | "done"
%%                                "backups": array of {"path": <path relative
%%                                         to data_dir>, "sha256": <hex of the
%%                                         backed-up region>, "size": <bytes>}
%%                              Written atomically (tmp + fsync + json:decode
%%                              self-check + rename + dir fsync) on every
%%                              transition.
%%   txn-<...>.backup/          region backups (RASN header+meta of dat files)
%%
%% Structural incomplete-txn predicate — authoritative definition. The
%% startup-side guards (A1 validate_boot_config.escript, A4 imboy_app) MUST
%% implement the same predicate against rekey-txn/; keep every consumer in
%% sync:
%%   rekey-txn/ missing                          -> no txn (NONE)
%%   any *.json unparseable / not a JSON object / missing or unknown "state"
%%                                               -> CORRUPT (refuse, exit 3)
%%   any *.json with state =/= "complete"        -> INCOMPLETE
%%   >= 2 incomplete manifests                   -> INCOMPLETE (multiple; refuse)
%%   any *.backup entry (dir OR bare file), absent from a manifest
%%                                               -> INCOMPLETE (orphan; refuse)
%%   lock present (regardless of holder)         -> INCOMPLETE
%%   only state="complete" manifests, no backups,
%%   no lock                                     -> COMPLETE (clean)
%%   complete manifest + backups/lock left over
%%   (crash inside the post-commit cleanup window) -> INCOMPLETE; resume
%%                                                   finishes the cleanup only
%% On success the tool deletes backups and the lock, keeping only the
%% state="complete" manifest(s).
%%
%% Guarantees:
%%   - Business data untouched: WAL, segments, snapshot/checkpoint bodies are
%%     never rewritten; only ra/<UID>/config, identity/*.term, ra/meta.dets
%%     (voted_for via DETS API) and the RASN Meta+CRC header region of
%%     **/*.dat files change.
%%   - Every write is atomic (tmp + fsync + rename + dir sync); directory
%%     sync failures are loud (never silently swallowed as success).
%%   - CRC32 is verified in FULL, streamed with bounded memory (8 MiB chunks,
%%     erlang:crc32/2 incremental): input proof before any patch and a fresh
%%     full re-verification of the patched byte stream after it. No CRC is
%%     skipped or narrowed; the crc_advance GF(2) linear push stays intact.
%%   - Transaction journal + region backups make every persistence boundary
%%     resumable; apply/resume are idempotent; binding checks refuse to
%%     restore a backup whose target file is neither in the "old region" nor
%%     the deterministic "patched region" state.
%%   - Exclusive lock: mutex comes from file:open([exclusive]) atomic create.
%%     A holder counts as alive only if the pid exists AND its process start
%%     ident matches (pid reuse => stale). If liveness cannot be determined
%%     the lock is refused with lock_holder_unverifiable (never fail open).
%%   - Liveness of the data dir: two independent signals (lsof limited to
%%     beam.smp holders + epmd registration of the bound node name); any
%%     positive signal refuses; if neither signal can be evaluated the guard
%%     refuses as liveness_unverifiable.
%%   - Refuses: multi-member, unknown storage format, corrupt CRC, live BEAM
%%     holding files, epmd-registered live node, unverifiable liveness,
%%     non-exclusive lock, node names exceeding 255 chars or insufficient free
%%     disk for varlen snapshot streaming rewrite, mixed identity (config /
%%     identity / dat metas / dets voted_for), corrupt / multiple / orphan
%%     txn state.
%%   - Pure OTP so it runs against any pinned env (OTP 27+).

main(Args) ->
    try run(Args) of
        ok -> release_lock(), halt(0);
        {refused, Reason} ->
            release_lock(),
            io:format("REFUSED: ~p~n", [Reason]), halt(3);
        {error, Reason} ->
            release_lock(),
            io:format("ERROR: ~p~n", [Reason]), halt(2)
    catch
        throw:{refused, Reason} ->
            release_lock(),
            io:format("REFUSED: ~p~n", [Reason]), halt(3);
        throw:{error, Reason} ->
            release_lock(),
            io:format("ERROR: ~p~n", [Reason]), halt(2);
        C:R:S ->
            release_lock(),
            io:format("CRASH ~p:~p~n~p~n", [C, R, S]), halt(1)
    end.

run(["plan", Dir, NewName]) -> cmd_plan(Dir, NewName);
run(["preflight", Dir, NewName]) -> cmd_preflight(Dir, NewName);
run(["status", Dir]) -> cmd_status(Dir);
run(["verify", Dir, Name]) -> cmd_verify(Dir, Name);
run(["apply", Dir, NewName]) -> cmd_apply(Dir, NewName, #{}), io:format("APPLY_OK~n");
run(["resume", Dir]) -> cmd_resume(Dir), io:format("RESUME_OK~n");
run(["reverse-rekey", Dir, OldName]) ->
    cmd_apply(Dir, OldName, #{mode => reverse}), io:format("REVERSE_OK~n");
run(_Other) ->
    io:format("usage: journal_node_rekey.escript "
              "plan|preflight|verify|apply|resume|reverse-rekey|status "
              "<data_dir> [name]~n"),
    halt(64).

%% ============================================================================
%% read-only: plan
%% ============================================================================
cmd_plan(Dir, NewName) ->
    Ctx = load_context(Dir),
    Old = ctx_old_node(Ctx),
    print_plan_report(Dir, NewName, Ctx, Old),
    case precheck(Dir, NewName, Ctx, plan) of
        ok -> io:format("  precheck: ok~n");
        {refused, R} ->
            io:format("  precheck: REFUSED ~p~n", [R]),
            io:format("REFUSED: ~p~n", [R]),
            halt(3);
        {error, R} ->
            io:format("ERROR: ~p~n", [R]), halt(2)
    end.

print_plan_report(Dir, NewName, Ctx, Old) ->
    LenOk = length(Old) =:= length(NewName),
    DatFiles = ctx_dat_files(Ctx),
    CRCReport = [begin
                     R = try check_dat_crc(P) catch _C:_R -> crash end,
                     {P, R}
                 end || P <- DatFiles],
    io:format("PLAN~n"),
    io:format("  data_dir: ~s~n", [Dir]),
    io:format("  uid: ~s~n", [ctx_uid(Ctx)]),
    io:format("  cluster: ~p~n", [ctx_cluster(Ctx)]),
    io:format("  old_node: ~s~n", [Old]),
    io:format("  new_node: ~s~n", [NewName]),
    io:format("  storage_format: ~s~n", [ctx_storage_format(Ctx)]),
    io:format("  members: ~p~n", [ctx_member_dirs(Ctx)]),
    io:format("  machine_version(snapshots): ~p~n",
              [[maps:get(machine_version, M, unknown)
                || {_, M} <- dat_metas(DatFiles), is_map(M)]]),
    io:format("  length_compat: ~s~n",
              [case {LenOk, DatFiles} of
                   {true, _} -> "equal-length (in-place pwrite)";
                   {false, []} -> "length-differs but NO RASN files (safe: only atomic rewrites)";
                   {false, _} -> "length-differs with RASN files (atomic streaming snapshot rewrite; body shifted intact)"
               end]),
    io:format("  crc_report:~n"),
    lists:foreach(fun({P, R}) -> io:format("    ~s -> ~p~n", [trim_prefix(P, Dir), R]) end, CRCReport),
    io:format("  rekey_txn: ~s~n", [txn_state_label(txn_dir(Dir))]),
    io:format("  changes:~n"),
    io:format("    ra/~s/config (id, initial_members)~n", [ctx_uid(Ctx)]),
    io:format("    identity/~s.term (server_id, members)~n", [ctx_cluster(Ctx)]),
    io:format("    ra/meta.dets voted_for (optional, runtime self-heals)~n"),
    case DatFiles of
        [] -> ok;
        _ -> io:format("    ~p RASN dat file(s) Meta+CRC header region~n", [length(DatFiles)])
    end.

%% ============================================================================
%% read-only: preflight — eligibility gate without lock & liveness
%% ============================================================================
cmd_preflight(Dir, NewName) ->
    Ctx = load_context(Dir),
    case precheck(Dir, NewName, Ctx, preflight) of
        ok ->
            io:format("PREFLIGHT~n"),
            io:format("  data_dir: ~s~n", [Dir]),
            io:format("  uid: ~s~n", [ctx_uid(Ctx)]),
            io:format("  cluster: ~p~n", [ctx_cluster(Ctx)]),
            io:format("  old_node: ~s~n", [ctx_old_node(Ctx)]),
            io:format("  new_node: ~s~n", [NewName]),
            io:format("  storage_format: ~s~n", [ctx_storage_format(Ctx)]),
            io:format("  members: ~p~n", [ctx_member_dirs(Ctx)]),
            io:format("  dat_files: ~p~n", [length(ctx_dat_files(Ctx))]),
            io:format("  rekey_txn: ~s~n", [txn_state_label(txn_dir(Dir))]),
            io:format("PREFLIGHT_OK~n");
        {refused, R} -> throw({refused, R});
        {error, R} -> throw({error, R})
    end.

%% ============================================================================
%% read-only: status
%% ============================================================================
cmd_status(Dir) ->
    io:format("STATUS~n"),
    io:format("  data_dir: ~s~n", [Dir]),
    print_status_context(Dir),
    TxnDir = txn_dir(Dir),
    io:format("  txn_dir: ~s~n", [TxnDir]),
    case txn_state(TxnDir) of
        none -> io:format("REKEY_TXN=NONE~n");
        {error, R} -> io:format("REKEY_TXN=ERROR ~p~n", [R]);
        State ->
            {Label, _} = txn_label(State),
            io:format("REKEY_TXN=~s~n", [Label]),
            print_txn_detail(State)
    end,
    print_lock_line(TxnDir),
    print_status_hint(TxnDir),
    ok.

print_status_context(Dir) ->
    try load_context(Dir) of
        C ->
            io:format("  uid: ~s~n", [ctx_uid(C)]),
            io:format("  cluster: ~p~n", [ctx_cluster(C)]),
            io:format("  storage_format: ~s~n", [ctx_storage_format(C)]),
            io:format("  members: ~p~n", [ctx_member_dirs(C)]),
            io:format("  dat_files: ~p~n", [length(ctx_dat_files(C))])
    catch
        _C:_R -> io:format("  context: unavailable (~p)~n", [_R])
    end.

print_status_hint(TxnDir) ->
    case txn_state(TxnDir) of
        {corrupt, _, _} ->
            io:format("  hint: corrupt manifest; manual decision required. "
                      "Data files may be mid-txn; inspect txn-*.backup, then "
                      "either restore regions manually or remove the corrupt "
                      "manifest + backups and re-apply after a human review.~n");
        {incomplete_multiple, _, _} ->
            io:format("  hint: multiple incomplete txns; refusing. Remove all "
                      "but the newest incomplete manifest + its backups only "
                      "after human review, then resume.~n");
        {incomplete_orphan_backup, _, _} ->
            io:format("  hint: orphan backup (no manifest). Manual review "
                      "required before touching data files.~n");
        {incomplete_lock_only, _, _} ->
            io:format("  hint: lock without manifest; resume clears it "
                      "(no data files were touched).~n");
        {cleanup_pending, _, _} ->
            io:format("  hint: txn was committed and verified; resume "
                      "finishes the leftover backup/lock cleanup.~n");
        {incomplete, _, _} ->
            io:format("  hint: resume the txn (exclusive lock + liveness "
                      "guards apply; data files not started or restored "
                      "first).~n");
        _ -> ok
    end.

%% ============================================================================
%% read-only: verify — full offline gate (config+identity+DETS+dat Meta+CRC)
%% ============================================================================
cmd_verify(Dir, Name) ->
    Ctx = load_context(Dir),
    TxnDir = txn_dir(Dir),
    case txn_state(TxnDir) of
        none -> io:format("REKEY_TXN=NONE~n");
        {complete, Complete, _} ->
            io:format("REKEY_TXN=COMPLETE~n"),
            lists:foreach(fun({F, _}) ->
                              io:format("  manifest: ~s state=complete~n", [F])
                          end, Complete);
        {error, RT} ->
            io:format("REKEY_TXN=ERROR ~p~n", [RT]),
            io:format("VERIFY_FAIL: {txn_state_error, ~p}~n", [RT]),
            halt(2);
        State ->
            {Label, _} = txn_label(State),
            io:format("REKEY_TXN=~s~n", [Label]),
            print_txn_detail(State),
            io:format("VERIFY_FAIL: {incomplete_txn, ~s}~n", [Label]),
            halt(2)
    end,
    case full_verify(Dir, Name, Ctx) of
        ok -> io:format("VERIFY_OK name=~s uid=~s~n", [Name, ctx_uid(Ctx)]);
        {error, R} -> io:format("VERIFY_FAIL: ~p~n", [R]), halt(2)
    end.

verify_for(Dir, Name, Ctx) ->
    Cluster = ctx_cluster(Ctx),
    Uid = ctx_uid(Ctx),
    Target = list_to_atom(Name),
    UidBin = list_to_binary(Uid),
    case parse_config(filename:join([Dir, "ra", Uid, "config"])) of
        {ok, #{id := {Cluster, Target}, cluster_name := Cluster,
               uid := UidBin, initial_members := Ids}} ->
            Voters = lists:sort([{Cluster, Target}]),
            case lists:sort(Ids) =:= Voters of
                true -> ok;
                false -> {error, {initial_members_mismatch, Ids, Voters}}
            end;
        {ok, Other} -> {error, {config_mismatch, Other}};
        {error, R} -> {error, {config_unreadable, R}}
    end.

%% full gate chain used by verify and by finalize (post-apply commit gate)
full_verify(Dir, Name, Ctx) ->
    Cluster = ctx_cluster(Ctx),
    Target = list_to_atom(Name),
    Chain = [fun() -> verify_for(Dir, Name, Ctx) end,
             fun() -> check_identity_file(Dir, Cluster, ctx_uid(Ctx), Target) end,
             fun() -> check_dets_voted(Dir, Cluster, Target) end,
             fun() -> check_all_dat_metas_strict(Dir, Cluster, Target) end,
             fun() -> check_all_dat_crc(Dir) end],
    first_error(Chain).

%% ============================================================================
%% apply — transactional rekey
%% ============================================================================
cmd_apply(Dir, NewName, Opts) ->
    Ctx = load_context(Dir),
    %% txn state first: an incomplete/corrupt txn means "run resume",
    %% regardless of the fresh-apply eligibility of the current identity
    case txn_state(txn_dir(Dir)) of
        none -> ok;
        {complete, _, _} -> ok;
        {error, R0} -> throw({error, R0});
        {corrupt, Corrupt0, _} -> throw({refused, {txn_corrupt, Corrupt0}});
        Other0 -> throw({refused, {incomplete_txn_resume_first,
                                   txn_brief(Other0)}})
    end,
    %% exclusivity and offline liveness first: a live holder must be refused
    %% as directory_in_use / live_node_registered regardless of the current
    %% eligibility of the bytes
    ok = enter_exclusive(Dir, Ctx),
    %% then re-check the current input under the lock; apply never trusts an
    %% old plan output (eligibility covers everything except lock & liveness)
    eligibility_throw(Dir, NewName, Ctx),
    %% re-scan under the lock: no competing tool process can interfere now.
    %% The lock entry is OUR own at this point, so the scan ignores it (the
    %% "lock present => incomplete" rule is for external observers).
    case txn_state_holding_lock(txn_dir(Dir)) of
        none -> ok;
        {complete, _, _} -> ok;
        {error, R} -> throw({error, R});
        {corrupt, Corrupt, _} -> throw({refused, {txn_corrupt, Corrupt}});
        Other -> throw({refused, {incomplete_txn_resume_first, txn_brief(Other)}})
    end,
    Old = ctx_old_node(Ctx),
    fault_gate("txn_create", before),
    TxnId = txn_id(Old, NewName),
    TxnPath = filename:join(txn_dir(Dir), TxnId ++ ".json"),
    ok = filelib:ensure_dir(TxnPath),
    ok = fsync_dir_must(Dir),
    write_txn(TxnPath, new_manifest(Dir, Ctx, TxnId, Old, NewName, Opts)),
    fault_gate("txn_create", 'after'),
    ok = apply_txn(Dir, TxnPath, Old, NewName),
    ok = finalize_txn(Dir, TxnPath, NewName),
    cleanup_after_commit(txn_dir(Dir), TxnId).

cmd_resume(Dir) ->
    Ctx = load_context(Dir),
    case txn_state(txn_dir(Dir)) of
        none -> throw({refused, no_incomplete_txn});
        {complete, _, _} -> throw({refused, no_incomplete_txn});
        {error, R} -> throw({error, R});
        {corrupt, Corrupt, _} -> throw({refused, {txn_corrupt, Corrupt}});
        {incomplete_multiple, Inc, _} ->
            throw({refused, {multiple_incomplete_txns,
                             [F || {F, _, _} <- Inc]}});
        {incomplete, {F, T, _}, _} -> resume_txn(Dir, Ctx, F, T);
        {incomplete_lock_only, _, _} -> resume_lock_only(Dir, Ctx);
        {incomplete_orphan_backup, B, _} ->
            throw({refused, {orphan_backup, B}});
        {cleanup_pending, Complete, Info} ->
            resume_cleanup_pending(Dir, Ctx, Complete, Info)
    end.

%% crash between lock creation and manifest creation: nothing was touched,
%% clearing the lock is the whole recovery.
resume_lock_only(Dir, Ctx) ->
    ok = enter_exclusive(Dir, Ctx),
    release_lock(),
    io:format("  nothing to replay: stale lock cleared (no manifest existed)~n"),
    ok.

%% commit happened, cleanup was interrupted: verify the binding, then finish
%% the cleanup (delete leftover backups + lock; keep the complete manifest).
resume_cleanup_pending(Dir, Ctx, Complete, Info) ->
    ok = enter_exclusive(Dir, Ctx),
    TxnDir = txn_dir(Dir),
    ok = validate_complete_bindings(Dir, Ctx, Complete),
    Backups = maps:get(backups, Info, []),
    lists:foreach(fun(B) ->
        Base = filename:rootname(B),
        Match = lists:any(fun({F, _}) ->
                              filename:rootname(F) =:= Base end, Complete),
        case Match of
            true ->
                ok = del_recursive(filename:join(TxnDir, Base ++ ".work")),
                ok = del_recursive(filename:join(TxnDir, B));
            false -> throw({refused, {orphan_backup, B}})
        end
    end, Backups),
    release_lock(),
    ok = fsync_dir_must(TxnDir),
    io:format("  cleanup finished for committed txn(s): ~p~n",
              [[F || {F, _} <- Complete]]),
    ok.

%% Resume of an interrupted (or cleanup-pending-committed) txn: restore the
%% region backups first, reset the step ledger, then replay idempotently.
resume_txn(Dir, Ctx, F, T) ->
    ok = enter_exclusive(Dir, Ctx),
    ok = validate_binding(Dir, Ctx, F, T),
    Old = binary_to_list(maps:get(<<"old">>, T)),
    New = binary_to_list(maps:get(<<"new">>, T)),
    TxnBase = filename:rootname(F),
    TxnPath = filename:join(txn_dir(Dir), F),
    io:format("resuming txn ~s: ~s -> ~s~n", [F, Old, New]),
    fault_gate("txn_restore", before),
    ok = restore_backups(txn_dir(Dir), TxnBase, T),
    fault_gate("txn_restore", 'after'),
    %% region restoration may roll artifacts back to the pre-write state, so
    %% the whole step ledger is reset and replayed (every step is idempotent)
    ok = write_txn(TxnPath, T#{<<"steps">> => #{}}),
    ok = apply_txn(Dir, TxnPath, Old, New),
    ok = finalize_txn(Dir, TxnPath, New),
    cleanup_after_commit(txn_dir(Dir), TxnBase).

%% The step machine. Every step is idempotent: re-running with the same inputs
%% produces the same bytes.
apply_txn(Dir, TxnPath, Old, New) ->
    Ctx = load_context(Dir),
    Uid = ctx_uid(Ctx),
    OldA = list_to_atom(Old),
    NewA = list_to_atom(New),
    step(TxnPath, "config", fun() -> config_step(Dir, Uid, OldA, NewA) end),
    step(TxnPath, "identity", fun() -> identity_step(Dir, ctx_cluster(Ctx), OldA, NewA) end),
    DatFiles = ctx_dat_files(load_context(Dir)),
    TxnDir = filename:dirname(TxnPath),
    TxnBase = filename:rootname(filename:basename(TxnPath)),
    dat_steps(TxnPath, Dir, TxnDir, TxnBase, DatFiles, OldA, NewA),
    step(TxnPath, "meta_dets", fun() -> meta_dets_step(Dir, OldA, NewA) end),
    ok.

config_step(Dir, Uid, OldA, NewA) ->
    ConfigPath = filename:join([Dir, "ra", Uid, "config"]),
    {ok, BinC} = file:read_file(ConfigPath),
    Term = parse_config_term(BinC),
    Out = iolist_to_binary(io_lib:format("~p.~n", [replace(Term, OldA, NewA)])),
    atomic_write(ConfigPath, Out).

identity_file(Dir, Cluster) ->
    filename:join([Dir, "identity", atom_to_list(Cluster) ++ ".term"]).

identity_step(Dir, Cluster, OldA, NewA) ->
    %% 精确路径（identity/<cluster>.term）：同目录可能残留上轮崩溃的
    %% *.rekey-tmp-* 文件，不能按「唯一文件」读取，否则 resume 永远失败。
    IdPath = identity_file(Dir, Cluster),
    {ok, IdBin} = file:read_file(IdPath),
    Term = binary_to_term(IdBin),
    atomic_write(IdPath, term_to_binary(replace(Term, OldA, NewA), [compressed])).

dat_steps(TxnPath, Dir, TxnDir, TxnBase, DatFiles, OldA, NewA) ->
    WorkDir = txn_work_dir(TxnDir, TxnBase),
    lists:foreach(fun(P) ->
        Rel = trim_prefix(P, Dir),
        StepName = "dat:" ++ Rel,
        step(TxnPath, StepName, fun() ->
            fault_gate(StepName ++ ":backup", before),
            ok = backup_dat_region(TxnPath, TxnDir, TxnBase, P, OldA, NewA),
            fault_gate(StepName ++ ":backup", 'after'),
            fault_gate(StepName ++ ":verify_input", before),
            WorkRel = string:trim(Rel, leading, "/"),
            WorkTmp = filename:join(WorkDir, WorkRel ++ ".tmp"),
            ok = patch_dat_dispatch(P, OldA, NewA, StepName, WorkTmp),
            fault_gate(StepName ++ ":patch", 'after')
        end)
    end, DatFiles),
    ok.

txn_work_dir(TxnDir, TxnBase) ->
    %% ".work" suffix is intentionally neither .json, .backup nor lock, so the
    %% three startup/txn structural predicates ignore it by contract while the
    %% manifest (started) + lock keep the transaction INCOMPLETE to observers.
    filename:join(TxnDir, TxnBase ++ ".work").

meta_dets_step(Dir, OldA, NewA) ->
    MetaPath = filename:join([Dir, "ra", "meta.dets"]),
    Cluster = ctx_cluster(load_context(Dir)),
    {ok, M} = dets:open_file(jnr_meta, [{file, MetaPath}]),
    Rows = dets:foldl(fun(E, A) -> [E | A] end, [], M),
    fault_gate("meta_dets:insert", before),
    lists:foreach(fun({U, Term, {Cl, VNode}, Applied}) when VNode =:= OldA ->
                      ok = dets:insert(M, {U, Term, {Cl, NewA}, Applied});
                     ({U, Term, Voted, Applied}) when Voted =:= OldA ->
                      %% legacy/bare-atom shape written by older tooling
                      ok = dets:insert(M, {U, Term, {Cluster, NewA}, Applied});
                     (_) -> ok
                  end, Rows),
    fault_gate("meta_dets:insert", 'after'),
    fault_gate("meta_dets:sync", before),
    ok = dets:sync(M),
    fault_gate("meta_dets:sync", 'after'),
    ok = dets:close(M).

finalize_txn(Dir, TxnPath, NewName) ->
    Ctx = load_context(Dir),
    case full_verify(Dir, NewName, Ctx) of
        ok ->
            fault_gate("txn_commit", before),
            T = read_txn_require(TxnPath),
            ok = write_txn(TxnPath, T#{<<"state">> => <<"complete">>}),
            fault_gate("txn_commit", 'after'),
            io:format("  txn committed: ~s~n", [filename:basename(TxnPath)]),
            ok;
        {error, R} ->
            T = read_txn_require(TxnPath),
            ok = write_txn(TxnPath,
                           T#{<<"state">> => <<"verify_failed">>,
                              <<"reason">> => list_to_binary(
                                  lists:flatten(io_lib:format("~0p", [R])))}),
            throw({error, {post_verify_failed, R}})
    end.

%% commit succeeded; remove work temps + backups + lock, keep complete manifest.
cleanup_after_commit(TxnDir, TxnBase) ->
    WorkRoot = txn_work_dir(TxnDir, TxnBase),
    BackupRoot = filename:join(TxnDir, TxnBase ++ ".backup"),
    %% .work first: any crash here leaves .backup in place => cleanup_pending
    %% (never bare lock-only with leftover .work). By the time .backup can be
    %% gone, .work is already removed.
    ok = del_recursive(WorkRoot),
    case del_recursive(BackupRoot) of
        ok -> ok;
        {error, R} ->
            io:format("  WARNING: backup cleanup failed ~p~n"
                      "  (txn is committed; resume finishes the cleanup)~n", [R])
    end,
    release_lock(),
    ok = fsync_dir_must(TxnDir),
    io:format("  cleanup: backups+work+lock removed, complete manifest kept~n"),
    ok.

%% ----------------------------------------------------------------------------
%% step helper: mark txn before, run, mark done after (each write atomic)
%% ----------------------------------------------------------------------------
step(TxnPath, Name, Fun) when is_list(Name) ->
    NameB = list_to_binary(Name),
    T = read_txn_require(TxnPath),
    Done0 = maps:get(<<"steps">>, T, #{}),
    case maps:get(NameB, Done0, not_done) of
        <<"done">> -> ok;
        _ ->
            write_txn(TxnPath, T#{<<"steps">> => Done0#{NameB => <<"running">>}}),
            fault_gate(Name, before),
            Fun(),
            fault_gate(Name, 'after'),
            T2 = read_txn_require(TxnPath),
            write_txn(TxnPath,
                      T2#{<<"steps">> =>
                              (maps:get(<<"steps">>, T2, #{}))#{NameB => <<"done">>}}),
            io:format("  step done: ~s~n", [Name])
    end.

%% deterministic fault injection for DR drills: env
%% JNR_FAULT_BEFORE=<substr> / JNR_FAULT_AFTER=<substr> makes the tool
%% simulate a hard crash (exit 9) at that boundary.
fault_gate(Name, Phase) ->
    EnvName = case Phase of
                  before -> "JNR_FAULT_BEFORE";
                  'after' -> "JNR_FAULT_AFTER"
              end,
    case os:getenv(EnvName, "") of
        "" -> ok;
        Pat ->
            case string:find(Name, Pat) =/= nomatch of
                true ->
                    io:format("  FAULT INJECTION (~p) at ~s — hard exit~n",
                              [Phase, Name]),
                    halt(9);
                false -> ok
            end
    end.

txn_dir(Dir) -> filename:join([Dir, "rekey-txn"]).

txn_id(Old, New) ->
    lists:flatten(io_lib:format("txn-~s-~s-~s",
                                [txn_name_part(Old), txn_name_part(New),
                                 base36(erlang:system_time(millisecond))])).

%% 事务文件名/备份目录名需在 NAME_MAX(255) 内：两个长节点名（上限 255 字符）
%% 直接拼入会超过 255，apply 在拿锁后失败。短名保持可读原样；长名截断并附
%% 全名 sha256 前缀（确定性、无碰撞歧义）。
txn_name_part(S) when length(S) =< 48 ->
    sanitize(S);
txn_name_part(S) ->
    Safe = sanitize(S),
    Prefix = lists:sublist(Safe, 24),
    Hash = binary_to_list(hex_sha(list_to_binary(Safe))),
    Prefix ++ "-" ++ lists:sublist(Hash, 32).

sanitize(S) -> [case C of $@ -> $A; _ -> C end || C <- S].

base36(N) when N < 36 -> [b36c(N)];
base36(N) -> base36(N div 36) ++ [b36c(N rem 36)].
b36c(N) when N < 10 -> N + $0;
b36c(N) -> N - 10 + $a.

%% ----------------------------------------------------------------------------
%% txn governance: the structural state of rekey-txn/
%% ----------------------------------------------------------------------------
txn_state(TxnDir) ->
    case file:list_dir(TxnDir) of
        {error, enoent} -> none;
        {error, R} -> {error, {txn_dir_unreadable, R}};
        {ok, Entries} -> txn_classify(TxnDir, lists:sort(Entries))
    end.

%% Same classification evaluated while WE hold the exclusive lock: the lock
%% file is our own, so it must not count as an external txn signal. External
%% observers (status/verify/preflight/startup guard) keep the full rule.
txn_state_holding_lock(TxnDir) ->
    case file:list_dir(TxnDir) of
        {error, enoent} -> none;
        {error, R} -> {error, {txn_dir_unreadable, R}};
        {ok, Entries} ->
            txn_classify(TxnDir, lists:delete("lock", lists:sort(Entries)))
    end.

txn_classify(TxnDir, Entries) ->
    Jsons = [E || E <- Entries, filename:extension(E) =:= ".json"],
    %% ANY entry named *.backup counts as a backup — a bare file (not a
    %% directory) is equally a leftover the startup guards will refuse on,
    %% so the structural predicate must treat it the same way (authoritative
    %% definition shared with validate_boot_config / imboy_app).
    Backups = [E || E <- Entries, filename:extension(E) =:= ".backup"],
    HasLock = lists:member("lock", Entries),
    {Corrupt, Incomplete, Complete} = txn_scan_jsons(TxnDir, Jsons),
    Info = #{backups => Backups, lock => HasLock},
    txn_verdict(Corrupt, Incomplete, Complete, Backups, HasLock, Info).

txn_scan_jsons(TxnDir, Jsons) ->
    lists:foldl(fun(F, {Cr, Inc, Co}) ->
        case read_txn(filename:join(TxnDir, F)) of
            {ok, T} ->
                case maps:get(<<"state">>, T) of
                    <<"complete">> -> {Cr, Inc, [{F, T} | Co]};
                    State -> {Cr, [{F, T, State} | Inc], Co}
                end;
            {error, R} -> {[{F, R} | Cr], Inc, Co}
        end
    end, {[], [], []}, Jsons).

txn_verdict([_ | _] = Corrupt, _Inc, _Co, _B, _L, Info) ->
    {corrupt, Corrupt, Info};
txn_verdict(_C, Inc, _Co, _B, _L, Info) when length(Inc) > 1 ->
    {incomplete_multiple, Inc, Info};
txn_verdict(_C, [F], _Co, _B, _L, Info) ->
    {incomplete, F, Info};
%% orphan backups (no manifest governs them) take precedence over the
%% lock-only case: patched data regions without a recovery record are the
%% dangerous state and must be refused, never silently cleared with the lock
txn_verdict([], [], [], [_ | _] = B, _L, Info) ->
    {incomplete_orphan_backup, B, Info};
txn_verdict([], [], [], [], true, Info) ->
    {incomplete_lock_only, none, Info};
txn_verdict([], [], [], [], false, _Info) ->
    none;
txn_verdict([], [], Complete, Backups, HasLock, Info) ->
    case Backups =/= [] orelse HasLock of
        true -> {cleanup_pending, Complete, Info};
        false -> {complete, Complete, Info}
    end.

txn_state_label(TxnDir) ->
    case txn_state(TxnDir) of
        none -> "NONE";
        {error, R} -> io_lib:format("ERROR(~p)", [R]);
        State -> element(1, txn_label(State))
    end.

txn_label({corrupt, _, _}) -> {"CORRUPT", corrupt};
txn_label({incomplete_multiple, _, _}) -> {"INCOMPLETE", multiple};
txn_label({incomplete, _, _}) -> {"INCOMPLETE", interrupted};
txn_label({incomplete_lock_only, _, _}) -> {"INCOMPLETE", lock_only};
txn_label({incomplete_orphan_backup, _, _}) -> {"INCOMPLETE", orphan_backup};
txn_label({cleanup_pending, _, _}) -> {"INCOMPLETE", cleanup_pending};
txn_label({complete, _, _}) -> {"COMPLETE", clean}.

txn_brief({incomplete, {F, _, _}, _}) -> {interrupted, F};
txn_brief({incomplete_multiple, Inc, _}) ->
    {multiple, [F || {F, _, _} <- Inc]};
txn_brief({incomplete_lock_only, _, _}) -> lock_only;
txn_brief({incomplete_orphan_backup, B, _}) -> {orphan_backup, B};
txn_brief({cleanup_pending, Complete, _}) ->
    {cleanup_pending, [F || {F, _} <- Complete]};
txn_brief(_) -> unknown.

print_txn_detail({corrupt, Corrupt, Info}) ->
    lists:foreach(fun({F, R}) ->
        io:format("  manifest: ~s state=UNPARSEABLE reason=~p~n", [F, R])
    end, Corrupt),
    print_txn_side(Info);
print_txn_detail({incomplete_multiple, Inc, Info}) ->
    lists:foreach(fun({F, T, State}) ->
        io:format("  manifest: ~s state=~s old=~s new=~s steps=~p~n",
                  [F, State, g(T, <<"old">>), g(T, <<"new">>),
                   maps:get(<<"steps">>, T, #{})])
    end, Inc),
    print_txn_side(Info);
print_txn_detail({incomplete, {F, T, State}, Info}) ->
    io:format("  manifest: ~s state=~s old=~s new=~s mode=~s steps=~p~n",
              [F, State, g(T, <<"old">>), g(T, <<"new">>),
               g(T, <<"mode">>), maps:get(<<"steps">>, T, #{})]),
    print_txn_side(Info);
print_txn_detail({incomplete_lock_only, _, Info}) ->
    print_txn_side(Info);
print_txn_detail({incomplete_orphan_backup, B, Info}) ->
    io:format("  orphan backups: ~p~n", [B]),
    print_txn_side(Info);
print_txn_detail({cleanup_pending, Complete, Info}) ->
    lists:foreach(fun({F, _}) ->
        io:format("  manifest: ~s state=complete (cleanup pending)~n", [F])
    end, Complete),
    print_txn_side(Info);
print_txn_detail({complete, Complete, Info}) ->
    lists:foreach(fun({F, _}) ->
        io:format("  manifest: ~s state=complete~n", [F])
    end, Complete),
    print_txn_side(Info).

g(T, K) -> maps:get(K, T, <<"?">>).

print_txn_side(Info) ->
    case maps:get(backups, Info, []) of
        [] -> ok;
        Bs -> io:format("  backups: ~p~n", [Bs])
    end,
    case maps:get(lock, Info, false) of
        true -> io:format("  lock: present (kept the txn incomplete)~n");
        false -> ok
    end.

print_lock_line(TxnDir) ->
    LockPath = filename:join(TxnDir, "lock"),
    case file:read_file_info(LockPath) of
        {error, _} -> io:format("  lock: absent~n");
        {ok, _} ->
            State = lock_owner_state(LockPath),
            AliveStr = case State of
                           alive -> "alive";
                           stale -> "stale(pid dead or reused)";
                           alive_unverifiable -> "alive_unverifiable(refuses)";
                           unreadable -> "unreadable(refuses)"
                       end,
            io:format("  lock: present holder_alive=~s holder=\"~s\"~n",
                      [AliveStr, lock_content(LockPath)])
    end.

lock_content(LockPath) ->
    case file:read_file(LockPath) of
        {ok, Bin} -> string:trim(binary_to_list(Bin));
        _ -> "<unreadable>"
    end.

read_txn_require(TxnPath) ->
    case read_txn(TxnPath) of
        {ok, T} -> T;
        {error, R} -> erlang:error({txn_unreadable_midflight, TxnPath, R})
    end.

%% The manifest is a real JSON object; unparseable bytes, non-objects, missing
%% or non-string "state" all count as corrupt (never as "no transaction").
read_txn(Path) ->
    case file:read_file(Path) of
        {ok, Bin} -> decode_txn_json(Bin);
        {error, R} -> {error, {txn_unreadable, R}}
    end.

decode_txn_json(Bin) ->
    try json:decode(Bin) of
        M when is_map(M) ->
            case maps:get(<<"state">>, M, undefined) of
                <<"started">> -> {ok, M};
                <<"verify_failed">> -> {ok, M};
                <<"complete">> -> {ok, M};
                undefined -> {error, txn_state_missing};
                Other -> {error, {txn_state_not_string, Other}}
            end;
        Other -> {error, {txn_not_object, Other}}
    catch
        _C:_R -> {error, {txn_unparseable_json, _R}}
    end.

write_txn(Path, T) ->
    Json = iolist_to_binary(json:encode(T)),
    atomic_write_json(Path, Json).

%% tmp + fsync + json:decode self-check + rename + dir fsync.
atomic_write_json(Path, Json) ->
    Tmp = Path ++ ".rekey-tmp-" ++
          integer_to_list(erlang:unique_integer([positive])),
    fault_gate("tmp_write", before),
    ok = file:write_file(Tmp, Json, [sync, exclusive]),
    fault_gate("tmp_write", 'after'),
    {ok, _} = decode_txn_json(Json),
    ok = file:rename(Tmp, Path),
    fault_gate("dir_sync", before),
    ok = fsync_dir_must(filename:dirname(Path)),
    fault_gate("dir_sync", 'after'),
    ok.

%% v5 manifest shape: a real JSON object the startup guards can json:decode.
new_manifest(Dir, Ctx, TxnId, Old, NewName, Opts) ->
    #{<<"state">> => <<"started">>,
      <<"uid">> => list_to_binary(ctx_uid(Ctx)),
      <<"old">> => list_to_binary(Old),
      <<"new">> => list_to_binary(NewName),
      <<"mode">> => mode_bin(maps:get(mode, Opts, forward)),
      <<"txn_id">> => list_to_binary(TxnId ++ ".json"),
      <<"data_dir">> => list_to_binary(Dir),
      <<"cluster">> => atom_to_binary(ctx_cluster(Ctx), utf8),
      <<"created_at">> => list_to_binary(iso8601_now()),
      <<"steps">> => #{},
      <<"backups">> => []}.

mode_bin(forward) -> <<"forward">>;
mode_bin(reverse) -> <<"reverse">>.

iso8601_now() ->
    calendar:system_time_to_rfc3339(erlang:system_time(millisecond),
                                    [{unit, millisecond}, {offset, "Z"}]).

hex_sha(Bin) -> iolist_to_binary(hex_nibbles(crypto:hash(sha256, Bin))).
hex_nibbles(<<>>) -> [];
hex_nibbles(<<N:4, Rest/bits>>) -> [hex_c(N) | hex_nibbles(Rest)].
hex_c(N) when N < 10 -> N + $0;
hex_c(N) -> N - 10 + $a.

%% ----------------------------------------------------------------------------
%% backups: RASN header+meta region (small) for crash recovery. Equal-length
%% rekeys back only that region; variable-length rekeys back the same small
%% header region plus kind=rasn-varlen and body_size (body itself never changes
%% bytes, only shifts file offset) so restore stitches old header + body from
%% the current target into a fresh temp file and atomically renames it back.
%% ----------------------------------------------------------------------------
backup_dat_region(TxnPath, TxnDir, TxnBase, Path, OldA, NewA) ->
    DataRoot = filename:dirname(TxnDir),
    Rel = string:trim(trim_prefix(Path, DataRoot), leading, "/"),
    BackupPath = filename:join([TxnDir, TxnBase ++ ".backup", Rel]),
    ok = filelib:ensure_dir(BackupPath),
    case file:read_file_info(BackupPath) of
        {ok, _} ->
            %% 备份文件已存在：可能是上轮崩溃在「备份落盘→manifest 记账」窗口
            %% 留下的未记账备份。读取其内容并补记账（幂等）；内容不可读/不合法
            %% 时由绑定检查与 fs 完整性拒绝，不静默继续。
            {ok, Existing} = file:read_file(BackupPath),
            ok = record_backup_entry(TxnPath, Rel, Existing,
                                     fun() -> backup_entry_extra(Path, Existing, OldA, NewA) end),
            ok;
        {error, enoent} ->
            {ok, Fd} = file:open(Path, [read, binary, raw]),
            {ok, <<"RASN", _V:8, _C:32, MetaSize:32>>} = file:pread(Fd, 0, 13),
            {ok, Region} = file:pread(Fd, 0, 13 + MetaSize),
            ok = file:close(Fd),
            Tmp = BackupPath ++ ".tmp-" ++
                  integer_to_list(erlang:unique_integer([positive])),
            ok = file:write_file(Tmp, Region, [sync, exclusive]),
            ok = file:rename(Tmp, BackupPath),
            ok = fsync_dir_must(filename:dirname(BackupPath)),
            ok = record_backup_entry(TxnPath, Rel, Region,
                                     fun() -> backup_entry_extra(Path, Region, OldA, NewA) end)
    end.

%% Pure decision: Extra ledger fields for a .dat backup entry given its old
%% Region header. Only uses BodySize = OldFileSize - byte_size(Region), valid
%% while target is still in its pre-step state (guaranteed at backup time).
backup_entry_extra(Path, Region, OldA, NewA) ->
    <<"RASN", _V:8, _C:32, OldMetaSize:32, OldMetaBin:OldMetaSize/binary>> = Region,
    NewMetaBin = patched_meta_bin(OldMetaBin, OldA, NewA),
    case byte_size(NewMetaBin) =:= OldMetaSize of
        true -> #{};
        false ->
            {ok, FI} = file:read_file_info(Path),
            BodySize = (FI#file_info.size - byte_size(Region)),
            #{<<"kind">> => <<"rasn-varlen">>, <<"body_size">> => BodySize}
    end.

%% Append the backup to the manifest's "backups" ledger (path + sha256 +
%% size + optional varlen fields) with an atomic manifest rewrite, so resume
%% binding checks and the orphan-backup rule have an authoritative record.
record_backup_entry(TxnPath, Rel, Region, ExtraFun) ->
    T = read_txn_require(TxnPath),
    RelB = list_to_binary(Rel),
    Entries = maps:get(<<"backups">>, T, []),
    Already = lists:any(fun(E) -> maps:get(<<"path">>, E) =:= RelB end, Entries),
    case Already of
        true -> ok;
        false ->
            Extra = ExtraFun(),
            Entry = maps:merge(
                      #{<<"path">> => RelB,
                        <<"sha256">> => hex_sha(Region),
                        <<"size">> => byte_size(Region)}, Extra),
            write_txn(TxnPath, T#{<<"backups">> => Entries ++ [Entry]})
    end.

%% Restore is only called after binding_backups proved every target is in a
%% known state; each restored region is read back and compared. The manifest
%% ledger is the authoritative backup list.
restore_backups(TxnDir, TxnBase, T) ->
    BackupRoot = filename:join([TxnDir, TxnBase ++ ".backup"]),
    WorkDir = txn_work_dir(TxnDir, TxnBase),
    Entries = maps:get(<<"backups">>, T, []),
    case file:list_dir(BackupRoot) of
        {error, enoent} ->
            case Entries of
                [] -> ok;
                _ -> erlang:error({backup_root_missing, TxnBase})
            end;
        {ok, _} ->
            DataRoot = filename:dirname(TxnDir),
            lists:foreach(fun(E) ->
                              restore_one(DataRoot, BackupRoot, WorkDir, E, T)
                          end, Entries)
    end.

restore_one(DataRoot, BackupRoot, WorkDir, E, T) ->
    Rel = binary_to_list(maps:get(<<"path">>, E)),
    Src = filename:join([BackupRoot, Rel]),
    Target = filename:join(DataRoot, Rel),
    {ok, Region} = file:read_file(Src),
    case maps:get(<<"kind">>, E, undefined) of
        <<"rasn-varlen">> ->
            restore_varlen_one(Target, WorkDir, Rel, Region, E, T);
        _ ->
            io:format("  restoring region backup -> ~s~n", [Rel]),
            {ok, Fd} = file:open(Target, [read, write, raw, binary]),
            try
                ok = file:pwrite(Fd, 0, Region),
                ok = file:sync(Fd)
            after
                ok = file:close(Fd)
            end,
            case read_prefix(Target, byte_size(Region)) of
                {ok, Region} -> ok;
                _ -> erlang:error({restore_verify_failed, Rel})
            end
    end.

%% IO adapter for variable-length restore: old header Region + unchanged Body
%% sliced from offset 13+NewMetaSize of the patched target, verified against
%% the old header's stored CRC32 and atomically renamed over Target.
restore_varlen_one(Target, WorkDir, Rel, Region, E, T) ->
    BodySize = maps:get(<<"body_size">>, E),
    Old = binary_to_list(maps:get(<<"old">>, T)),
    New = binary_to_list(maps:get(<<"new">>, T)),
    {NewHeader, NewMetaSize} = expected_varlen_header(Region, Old, New, BodySize),
    <<"RASN", _V:8, OldCrc:32, _M:32, _/binary>> = Region,
    OldRegionSize = byte_size(Region),
    OldTotalSize = OldRegionSize + BodySize,
    io:format("  restoring varlen snapshot backup -> ~s~n", [Rel]),
    {ok, FI} = file:read_file_info(Target),
    TargetSize = FI#file_info.size,
    AlreadyOld = TargetSize =:= OldTotalSize
                 andalso read_prefix(Target, OldRegionSize) =:= {ok, Region},
    case AlreadyOld of
        true -> ok;
        false ->
            true = (TargetSize =:= byte_size(NewHeader) + BodySize),
            {ok, NewHeader} = read_prefix(Target, byte_size(NewHeader)),
            TmpPath = filename:join(WorkDir, Rel ++ ".restore-tmp"),
            ok = del_regular_if_exists(TmpPath),
            ok = filelib:ensure_dir(TmpPath),
            {ok, SrcFd} = file:open(Target, [read, binary, raw]),
            try
            {ok, DstFd} = file:open(TmpPath, [write, binary, raw, exclusive]),
            try
                ok = file:write(DstFd, Region),
                ok = stream_copy_range(SrcFd, DstFd, 13 + NewMetaSize, BodySize),
                ok = preserve_file_metadata(TmpPath, DstFd, FI),
                ok = file:sync(DstFd)
                after
                    ok = file:close(DstFd)
                end
            after
                ok = file:close(SrcFd)
            end,
            ok = assert_stream_crc(TmpPath, OldTotalSize, OldCrc),
            ok = file:rename(TmpPath, Target),
            ok = fsync_dir_must(filename:dirname(Target)),
            {ok, Region} = read_prefix(Target, OldRegionSize),
            ok
    end.

del_regular_if_exists(Path) ->
    case file:delete(Path) of
        ok -> ok;
        {error, enoent} -> ok;
        {error, R} -> {error, R}
    end.

list_backup_files(Root, Sub) ->
    Dir = case Sub of
              "" -> Root;
              _ -> filename:join(Root, Sub)
          end,
    case file:list_dir(Dir) of
        {error, _} -> [];
        {ok, Entries} ->
            lists:append(
              [case filelib:is_dir(filename:join(Dir, E)) of
                   true ->
                       Sub2 = case Sub of "" -> E; _ -> filename:join(Sub, E) end,
                       list_backup_files(Root, Sub2);
                   false ->
                       case is_tmp_name(E) of
                           true -> [];
                           false ->
                               case Sub of
                                   "" -> [E];
                                   _ -> [filename:join(Sub, E)]
                               end
                       end
               end || E <- Entries])
    end.

is_tmp_name(E) ->
    filename:extension(E) =:= ".tmp" orelse
    string:find(E, ".tmp-") =/= nomatch.

del_recursive(Path) ->
    case filelib:is_dir(Path) of
        false ->
            %% 普通文件（如 contract 允许的裸 *.backup 条目）：直接删除，不能把它
            %% 交给 file:list_dir（enotdir 导致 delete badmatch 崩溃）。
            case file:delete(Path) of
                ok -> ok;
                {error, enoent} -> ok;
                {error, R} -> {error, {del_failed, Path, R}}
            end;
        true ->
            case file:list_dir(Path) of
                {error, enoent} -> ok;
                {error, R} -> {error, {del_failed, Path, R}};
                {ok, Entries} -> del_entries(Path, Entries)
            end
    end.

del_entries(Path, Entries) ->
    R = lists:foldl(fun(E, Acc) ->
            P = filename:join(Path, E),
            Del = case filelib:is_dir(P) of
                      true -> del_recursive(P);
                      false -> file:delete(P)
                  end,
            case {Acc, Del} of
                {ok, ok} -> ok;
                {ok, Err} -> Err;
                _ -> Acc
            end
        end, ok, Entries),
    case R of
        ok -> file:del_dir(Path);
        Other -> Other
    end.

%% ----------------------------------------------------------------------------
%% binding checks (resume): the txn must belong to this directory and every
%% backup target must be in a known state before anything is written back.
%% ----------------------------------------------------------------------------
validate_binding(Dir, Ctx, F, T) ->
    Required = [<<"uid">>, <<"old">>, <<"new">>, <<"mode">>, <<"state">>,
                <<"steps">>, <<"txn_id">>, <<"data_dir">>, <<"cluster">>,
                <<"created_at">>, <<"backups">>],
    case [K || K <- Required, not maps:is_key(K, T)] of
        [] -> ok;
        Missing -> throw({refused, {txn_manifest_missing_fields, Missing}})
    end,
    case maps:get(<<"uid">>, T) =:= list_to_binary(ctx_uid(Ctx)) of
        true -> ok;
        false ->
            throw({refused, {txn_uid_mismatch, maps:get(<<"uid">>, T),
                             ctx_uid(Ctx)}})
    end,
    case maps:get(<<"txn_id">>, T) =:= list_to_binary(F) of
        true -> ok;
        false ->
            throw({refused, {txn_id_mismatch, maps:get(<<"txn_id">>, T), F}})
    end,
    Old = binary_to_list(maps:get(<<"old">>, T)),
    New = binary_to_list(maps:get(<<"new">>, T)),
    ok = valid_node_name_throw(Old),
    ok = valid_node_name_throw(New),
    case Old =/= New of
        true -> ok;
        false -> throw({refused, txn_old_new_equal})
    end,
    case lists:member(maps:get(<<"mode">>, T),
                      [<<"forward">>, <<"reverse">>]) of
        true -> ok;
        false -> throw({refused, {txn_unknown_mode, maps:get(<<"mode">>, T)}})
    end,
    case known_state(maps:get(<<"state">>, T)) of
        true -> ok;
        false ->
            throw({refused, {txn_unknown_state, maps:get(<<"state">>, T)}})
    end,
    ok = validate_steps(maps:get(<<"steps">>, T)),
    ok = binding_names(Dir, Ctx, Old, New),
    ok = binding_backups(Dir, txn_dir(Dir), filename:rootname(F), T, Old, New),
    ok.

known_state(<<"started">>) -> true;
known_state(<<"complete">>) -> true;
known_state(<<"verify_failed">>) -> true;
known_state(_) -> false.

validate_steps(Steps) when is_map(Steps) ->
    case [K || {K, V} <- maps:to_list(Steps),
               V =/= <<"running">>, V =/= <<"done">>] of
        [] -> ok;
        Bad -> throw({refused, {txn_unknown_step_state, Bad}})
    end;
validate_steps(Other) ->
    throw({refused, {txn_steps_not_object, Other}}).

binding_names(Dir, Ctx, Old, New) ->
    ConfigNames = config_node_names(Dir, ctx_uid(Ctx)),
    IdentityNames = identity_node_names(Dir, ctx_cluster(Ctx)),
    DatNames = dat_node_names(ctx_dat_files(Ctx)),
    DetsNames = voted_node_names(Dir),
    Bad = [N || N <- lists:usort(ConfigNames ++ IdentityNames ++
                                    DatNames ++ DetsNames),
                N =/= Old, N =/= New],
    case Bad of
        [] -> ok;
        _ -> throw({refused, {binding_identity_mismatch, Bad}})
    end.

binding_backups(Dir, TxnDir, TxnBase, T, Old, New) ->
    BackupRoot = filename:join([TxnDir, TxnBase ++ ".backup"]),
    Entries = maps:get(<<"backups">>, T, []),
    case file:list_dir(BackupRoot) of
        {error, enoent} ->
            case Entries of
                [] -> ok;
                _ -> throw({refused, {backup_root_missing, TxnBase}})
            end;
        {error, R} -> throw({refused, {backup_root_unreadable, R}});
        {ok, _} ->
            Actual = list_backup_files(BackupRoot, ""),
            ManPaths = [binary_to_list(maps:get(<<"path">>, E))
                        || E <- Entries],
            Orphans = [A || A <- Actual, not lists:member(A, ManPaths)],
            %% 崩溃窗口（备份已落盘、manifest 尚未记账）：仅当目标文件当前仍
            %% 逐字节等于备份内容（未改写旧区域）时可安全忽略——replay 会补记账
            %% 并重做该步骤；目标已被改写却存在未记账备份 → 危险，照旧拒绝。
            Remaining = [A || A <- Orphans,
                              not orphan_backup_matches_unpatched_target(Dir, BackupRoot, A)],
            case Remaining of
                [] -> ok;
                _ -> throw({refused, {orphan_backup, Remaining}})
            end,
            lists:foreach(fun(E) ->
                binding_backup_one(Dir, BackupRoot, E, Old, New)
            end, Entries)
    end.

orphan_backup_matches_unpatched_target(Dir, BackupRoot, Rel) ->
    Src = filename:join(BackupRoot, Rel),
    Target = filename:join(Dir, Rel),
    case file:read_file(Src) of
        {ok, Region} when byte_size(Region) > 0 ->
            case read_prefix(Target, byte_size(Region)) of
                {ok, Region} -> true;
                _ -> false
            end;
        _ ->
            false
    end.

read_prefix(Path, N) ->
    case file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try
                case file:pread(Fd, 0, N) of
                    {ok, Bin} when byte_size(Bin) =:= N -> {ok, Bin};
                    _ -> error
                end
            after
                file:close(Fd)
            end;
        _ ->
            error
    end.

binding_backup_one(DataRoot, BackupRoot, E, Old, New) ->
    Rel = binary_to_list(maps:get(<<"path">>, E)),
    Src = filename:join([BackupRoot, Rel]),
    Target = filename:join(DataRoot, Rel),
    Region =
        case file:read_file(Src) of
            {ok, R0} -> R0;
            %% 清单已记录但备份文件丢失：明确 REFUSED（exit 3）而不是 badmatch 崩溃。
            {error, RR} -> throw({refused, {backup_file_missing, Rel, RR}})
        end,
    %% ledger integrity: sha256 + size recorded in the manifest must match
    %% the backup bytes actually on disk
    case {binary_to_list(maps:get(<<"sha256">>, E)),
          maps:get(<<"size">>, E)} =:= {binary_to_list(hex_sha(Region)),
                                        byte_size(Region)} of
        true -> ok;
        false -> throw({refused, {backup_ledger_mismatch, Rel}})
    end,
    case maps:get(<<"kind">>, E, undefined) of
        <<"rasn-varlen">> ->
            binding_varlen_target(Rel, Target, Region, E, Old, New);
        _ ->
            binding_fixed_target(Rel, Target, Region, Old, New)
    end.

binding_fixed_target(Rel, Target, Region, Old, New) ->
    case file:read_file_info(Target) of
        {error, R} ->
            throw({refused, {backup_target_missing, Rel, R}});
        {ok, #file_info{size = Size}} ->
            case Size >= byte_size(Region) of
                false -> throw({refused, {backup_target_too_small, Rel}});
                true ->
                    case read_prefix(Target, byte_size(Region)) of
                        {ok, Cur} -> binding_region_state(Rel, Cur, Region, Size, Old, New);
                        error -> throw({refused, {backup_target_too_small, Rel}})
                    end
            end
    end.

%% Atomic temp+rename means the target on disk is always EITHER the complete old
%% snapshot or the complete patched snapshot, never a partially written one.
binding_varlen_target(Rel, Target, Region, E, Old, New) ->
    BodySize = case maps:get(<<"body_size">>, E, undefined) of
                   N when is_integer(N), N >= 0 -> N;
                   _ -> throw({refused, {backup_ledger_mismatch, Rel}})
               end,
    ExpectedNew =
        try expected_varlen_header(Region, Old, New, BodySize)
        catch _C:_R -> throw({refused, {backup_target_unknown_state, Rel}})
        end,
    {NewHeader, _NewMetaSize} = ExpectedNew,
    OldRegionSize = byte_size(Region),
    OldTotalSize = OldRegionSize + BodySize,
    NewTotalSize = byte_size(NewHeader) + BodySize,
    case file:read_file_info(Target) of
        {error, R} ->
            throw({refused, {backup_target_missing, Rel, R}});
        {ok, #file_info{size = Size}} ->
            MaxHead = erlang:max(OldRegionSize, byte_size(NewHeader)),
            CurHead = case read_prefix(Target, erlang:min(Size, MaxHead)) of
                          {ok, B} -> B;
                          _ -> <<>>
                      end,
            case (Size =:= OldTotalSize andalso has_bin_prefix(CurHead, Region))
                 orelse (Size =:= NewTotalSize andalso has_bin_prefix(CurHead, NewHeader)) of
                true -> ok;
                false -> throw({refused, {backup_target_unknown_state, Rel}})
            end
    end.

has_bin_prefix(Bin, Prefix) when is_binary(Bin), byte_size(Bin) >= byte_size(Prefix) ->
    binary:part(Bin, 0, byte_size(Prefix)) =:= Prefix;
has_bin_prefix(_, _) -> false.

binding_region_state(Rel, Cur, Region, Size, Old, New) ->
    case Cur =:= Region of
        true -> ok;  %% old region: step not yet applied (or rolled back)
        false ->
            case expected_patched_region(Region, Size, Old, New) of
                {ok, Expected} ->
                    case Cur =:= Expected of
                        true -> ok;  %% patched region: step already applied
                        false ->
                            throw({refused, {backup_target_unknown_state, Rel}})
                    end;
                {error, R} ->
                    throw({refused, {backup_target_state_undecidable, Rel, R}})
            end
    end.

%% Deterministically recompute what the patched header region must look like.
expected_patched_region(Region, Size, Old, New) ->
    case Region of
        <<"RASN", Ver:8, OldCrc:32, MetaSize:32, MetaBin/binary>>
        when byte_size(MetaBin) =:= MetaSize ->
            try
                Meta = binary_to_term(MetaBin),
                MetaBin2 = term_to_binary(replace(Meta,
                                                  list_to_atom(Old),
                                                  list_to_atom(New))),
                case byte_size(MetaBin2) of
                    MetaSize ->
                        Delta = erlang:crc32(<<MetaSize:32, MetaBin/binary>>)
                                bxor erlang:crc32(<<MetaSize:32,
                                                    MetaBin2/binary>>),
                        BodyLen = Size - 13 - MetaSize,
                        NewCrc = OldCrc bxor crc_advance(Delta, BodyLen),
                        {ok, <<"RASN", Ver, NewCrc:32, MetaSize:32,
                               MetaBin2/binary>>};
                    _ -> {error, meta_size_changed}
                end
            catch
                _C:_R -> {error, {meta_patch_failed, _R}}
            end;
        _ -> {error, region_not_rasn}
    end.

validate_complete_bindings(_Dir, _Ctx, []) -> ok;
validate_complete_bindings(Dir, Ctx, [{F, T} | Rest]) ->
    case maps:get(<<"uid">>, T, undefined) =:=
             list_to_binary(ctx_uid(Ctx)) of
        true -> validate_complete_bindings(Dir, Ctx, Rest);
        false ->
            throw({refused, {txn_uid_mismatch, F,
                             maps:get(<<"uid">>, T, undefined),
                             ctx_uid(Ctx)}})
    end.

%% ----------------------------------------------------------------------------
%% eligibility checks (plan/preflight/apply share them; lock & liveness are
%% added per mode)
%% ----------------------------------------------------------------------------
eligibility_throw(Dir, NewName, Ctx) ->
    case precheck(Dir, NewName, Ctx, apply) of
        ok -> ok;
        {refused, R} -> throw({refused, R});
        {error, R} -> throw({error, R})
    end.

precheck(Dir, NewName, Ctx, Mode) ->
    Base = eligibility_checks(Dir, NewName, Ctx),
    Extra = case Mode of
                plan -> [fun() -> txn_eligibility(Dir) end,
                         fun() -> lock_check(Dir, plan) end,
                         fun() -> live_check(Dir, Ctx) end];
                preflight -> [fun() -> txn_eligibility(Dir) end];
                _ -> []
            end,
    first_error(Base ++ Extra).

eligibility_checks(Dir, NewName, Ctx) ->
    [fun() -> single_member_identity_check(Ctx) end,
     fun() -> mixed_identity_check(Ctx) end,
     fun() ->
         case string:trim(ctx_storage_format(Ctx)) of
             "wal-v1" -> ok;
             F -> {refused, {unknown_storage_format, F}}
         end
     end,
     fun() ->
         case ctx_member_dirs(Ctx) of
             [_] -> ok;
             Ms -> {refused, {not_single_member, Ms}}
         end
     end,
     fun() -> valid_node_name(NewName) end,
     fun() ->
         case ctx_old_node(Ctx) =:= NewName of
             true -> {refused, same_name};
             false -> ok
         end
     end,
     fun() -> dat_crc_check(Ctx) end,
     fun() -> dat_meta_check(Ctx) end,
     fun() -> meta_dets_readable(Dir) end,
     fun() -> varlen_disk_space_check(Ctx, NewName) end].

txn_eligibility(Dir) ->
    case txn_state(txn_dir(Dir)) of
        none -> ok;
        {complete, _, _} -> ok;
        {error, R} -> {error, R};
        {corrupt, Corrupt, _} -> {refused, {txn_corrupt, Corrupt}};
        {incomplete_multiple, Inc, _} ->
            {refused, {multiple_incomplete_txns, [F || {F, _, _} <- Inc]}};
        {incomplete, {F, _, _}, _} -> {refused, {incomplete_txn_exists, F}};
        {incomplete_lock_only, _, _} ->
            {refused, incomplete_txn_exists_lock_only};
        {incomplete_orphan_backup, B, _} -> {refused, {orphan_backup, B}};
        {cleanup_pending, Complete, _} ->
            {refused, {incomplete_txn_cleanup_pending,
                       [F || {F, _} <- Complete]}}
    end.

first_error([]) -> ok;
first_error([F | Rest]) ->
    case F() of
        ok -> first_error(Rest);
        Other -> Other
    end.

dat_crc_check(Ctx) ->
    Bad = [P || P <- ctx_dat_files(Ctx),
                (try check_dat_crc(P) catch _C:_R -> crash end) =/= ok],
    case Bad of
        [] -> ok;
        _ -> {refused, {corrupt_crc, Bad}}
    end.

dat_meta_check(Ctx) ->
    Bad = [P || P <- ctx_dat_files(Ctx),
                not is_map(try dat_meta(P) catch _C:_R -> crash end)],
    case Bad of
        [] -> ok;
        _ -> {refused, {dat_meta_unreadable, Bad}}
    end.

meta_dets_readable(Dir) ->
    MetaPath = filename:join([Dir, "ra", "meta.dets"]),
    case file:read_file_info(MetaPath) of
        {error, enoent} -> {refused, meta_dets_missing};
        {error, R} -> {refused, {meta_dets_stat_failed, R}};
        {ok, _} ->
            case dets:open_file(jnr_elig, [{file, MetaPath},
                                           {access, read},
                                           {repair, false}]) of
                {ok, M} ->
                    _ = dets:foldl(fun(E, A) -> [E | A] end, [], M),
                    ok = dets:close(M),
                    ok;
                {error, R} -> {refused, {meta_dets_unreadable, R}}
            end
    end.

%% Variable-length names with RASN .dat files are supported via atomic streaming
%% temp-file rewrite (one file at a time, temp renamed over target). Because the
%% temp file lives until rename, peak extra disk is the largest rewritten temp
%% size (not the sum of all dat files). Check available space on Dir's filesystem
%% before any mutation. Read-only check used by plan/preflight/apply alike.
varlen_disk_space_check(Ctx, NewName) ->
    Dir = ctx_dir(Ctx),
    Old = ctx_old_node(Ctx),
    OldA = list_to_atom(Old),
    NewA = list_to_atom(NewName),
    DatFiles = ctx_dat_files(Ctx),
    NeedBytes = varlen_max_tmp_bytes(DatFiles, OldA, NewA),
    case NeedBytes of
        0 -> ok;
        _ ->
            case dir_free_bytes(Dir) of
                {ok, Avail} when Avail >= NeedBytes -> ok;
                {ok, Avail} ->
                    {refused, {insufficient_disk_space_for_varlen_rekey,
                               {available, Avail}, {required, NeedBytes}}};
                {error, R} ->
                    {refused, {disk_free_space_unverifiable, R}}
            end
    end.

%% Pure computation over headers/sizes: max temp file byte size for a variable-
%% length .dat (files needing no size change stay on in-place pwrite and need 0).
varlen_max_tmp_bytes(DatFiles, OldA, NewA) ->
    lists:max([0 | [varlen_tmp_size_for_dat(P, OldA, NewA) || P <- DatFiles]]).

varlen_tmp_size_for_dat(Path, OldA, NewA) ->
    {ok, Fd} = file:open(Path, [read, binary, raw]),
    try
        {ok, #file_info{size = Size}} = file:read_file_info(Fd),
        {ok, <<"RASN", _V:8, _C:32, MetaSize:32>>} = file:pread(Fd, 0, 13),
        {ok, MetaBin} = file:pread(Fd, 13, MetaSize),
        MetaBin2 = term_to_binary(replace(binary_to_term(MetaBin), OldA, NewA)),
        case byte_size(MetaBin2) of
            MetaSize -> 0;
            NewMetaSize ->
                BodyLen = Size - 13 - MetaSize,
                13 + NewMetaSize + BodyLen
        end
    after
        ok = file:close(Fd)
    end.

dir_free_bytes(Dir) ->
    Df = os:find_executable("df"),
    case Df of
        false -> {error, df_unavailable};
        _ -> run_df_free(Df, Dir)
    end.

run_df_free(Df, Dir) ->
    Port = open_port({spawn_executable, Df},
                     [binary, exit_status, stderr_to_stdout, hide,
                      {args, ["-Pk", Dir]}]),
    collect_df(Port, <<>>).

collect_df(Port, Acc) ->
    receive
        {Port, {data, Bin}} -> collect_df(Port, <<Acc/binary, Bin/binary>>);
        {Port, {exit_status, 0}} ->
            parse_df_avail(Acc);
        {Port, {exit_status, Code}} ->
            {error, {df_exit_nonzero, Code, string:slice(string:trim(binary_to_list(Acc)), 0, 200)}}
    after 10000 ->
        close_port_quietly(Port),
        {error, df_timeout}
    end.

close_port_quietly(Port) ->
    try port_close(Port) catch _:_ -> ok end.

parse_df_avail(Bin) ->
    Lines = [string:trim(L) || L <- string:split(binary_to_list(Bin), "\n", all),
                               string:trim(L) =/= ""],
    case Lines of
        [_Header | _Rows] ->
            Last = string:tokens(lists:last(Lines), " \t"),
            case Last of
                [_Fs, _Blocks, _Used, AvailStr | _] ->
                    try {ok, list_to_integer(AvailStr) * 1024}
                    catch _:_ -> {error, {df_parse_failed, Last}}
                    end;
                _ -> {error, {df_parse_failed, Last}}
            end;
        _ -> {error, {df_empty_output, binary_to_list(Bin)}}
    end.

%% 单成员/身份结构门槛：原地重签只支持单成员 wal-v1 目录。config 的 id /
%% cluster_name / initial_members 与 identity/<cluster>.term 的 schema_version /
%% system / cluster / server_id / uid / members 必须在加锁与任何改写之前自洽且
%% 指向同一旧名——否则写入后 finalize verify 必败，且 resume 会重复同一失败。
single_member_identity_check(Ctx) ->
    Dir = ctx_dir(Ctx),
    Cluster = ctx_cluster(Ctx),
    Uid = ctx_uid(Ctx),
    UidBin = list_to_binary(Uid),
    case parse_config(filename:join([Dir, "ra", Uid, "config"])) of
        {ok, #{id := {Cluster, OldA}, cluster_name := Cluster,
               uid := UidBin, initial_members := [{Cluster, OldA}]}}
        when is_atom(OldA) ->
            case file:read_file(identity_file(Dir, Cluster)) of
                {ok, B} ->
                    try binary_to_term(B) of
                        #{schema_version := 1, server_id := {Cluster, OldA},
                          cluster := Cluster, uid := UidBin,
                          members := [OldA]} ->
                            ok;
                        _ ->
                            {refused, {single_member_identity_mismatch, Cluster}}
                    catch
                        _:_ -> {refused, {identity_file_invalid, Cluster}}
                    end;
                {error, R} ->
                    {refused, {identity_file_unreadable, R}}
            end;
        {ok, Cfg} ->
            {refused, {not_single_member_identity,
                       maps:get(initial_members, Cfg, undefined)}};
        {error, R} ->
            {refused, {config_unreadable, R}}
    end.

%% mixed identity: every identity-bearing surface (config, identity term, dat
%% metas, dets voted_for) must currently agree on ONE name
mixed_identity_check(Ctx) ->
    Dir = ctx_dir(Ctx),
    ConfigNames = config_node_names(Dir, ctx_uid(Ctx)),
    IdentityNames = identity_node_names(Dir, ctx_cluster(Ctx)),
    DatNames = dat_node_names(ctx_dat_files(Ctx)),
    DetsNames = voted_node_names(Dir),
    All = lists:usort(ConfigNames ++ IdentityNames ++ DatNames ++ DetsNames),
    case All of
        [_One] -> ok;
        [] -> ok;
        _ -> {refused, {mixed_identity, All}}
    end.

config_node_names(Dir, Uid) ->
    case parse_config(filename:join([Dir, "ra", Uid, "config"])) of
        {ok, #{id := {_, N}}} -> [atom_to_list(N)];
        _ -> []
    end.

identity_node_names(Dir, Cluster) ->
    case file:read_file(identity_file(Dir, Cluster)) of
        {ok, B} ->
            try binary_to_term(B) of
                #{server_id := {_, N}} when is_atom(N) -> [atom_to_list(N)];
                _ -> []
            catch
                _:_ -> []
            end;
        _ -> []
    end.

dat_node_names(Files) ->
    lists:append([case try dat_meta(P) catch _C:_R -> crash end of
                      #{cluster := Cl} when is_map(Cl) ->
                          [atom_to_list(N) || {{_, N}, _} <- maps:to_list(Cl)];
                      _ -> []
                  end || P <- Files]).

voted_node_names(Dir) ->
    MetaPath = filename:join([Dir, "ra", "meta.dets"]),
    case file:read_file_info(MetaPath) of
        {error, _} -> [];
        {ok, _} ->
            case dets:open_file(jnr_mixed, [{file, MetaPath},
                                            {access, read},
                                            {repair, false}]) of
                {ok, M} ->
                    Rows = dets:foldl(fun(E, A) -> [E | A] end, [], M),
                    ok = dets:close(M),
                    %% voted_for 是 option(ra_server_id())：undefined 表示未投票
                    %% （合法态），不是身份名；未知形态忽略而非制造 mixed 拒绝。
                    lists:filtermap(fun(Row) -> voted_name(Row) end, Rows);
                {error, _} -> []
            end
    end.

voted_name({_, _, V, _}) ->
    case V of
        {_, N} when is_atom(N), N =/= undefined -> {true, atom_to_list(N)};
        N when is_atom(N), N =/= undefined -> {true, atom_to_list(N)};
        _ -> false
    end;
voted_name(_) ->
    false.

%% ----------------------------------------------------------------------------
%% guards
%% ----------------------------------------------------------------------------
%% enter_exclusive = the exact same guard stack for apply and resume, which
%% makes them provably equivalent on exclusivity and offline liveness.
enter_exclusive(Dir, Ctx) ->
    case exclusive_lock(Dir) of
        ok -> ok;
        {refused, LR} -> throw({refused, LR});
        {error, LE} -> throw({error, LE})
    end,
    case live_check(Dir, Ctx) of
        ok -> ok;
        {refused, VR} -> throw({refused, VR});
        {error, VE} -> throw({error, VE})
    end.

%% plan never creates anything inside the data directory: only report a lock
%% whose owner is still alive (another tool run in progress).
lock_check(Dir, plan) ->
    LockPath = filename:join([txn_dir(Dir), "lock"]),
    case file:read_file_info(LockPath) of
        {ok, _} ->
            case lock_owner_state(LockPath) of
                alive -> {refused, {locked, LockPath}};
                alive_unverifiable ->
                    {refused, {lock_holder_unverifiable, LockPath}};
                unreadable -> {refused, {lock_content_unreadable, LockPath}};
                stale -> ok
            end;
        _ ->
            ok
    end.

exclusive_lock(Dir) ->
    LockPath = lock_path(Dir),
    ok = filelib:ensure_dir(LockPath),
    case file:open(LockPath, [write, exclusive]) of
        {ok, Fd} -> write_lock(Fd, LockPath);
        {error, eexist} ->
            case lock_owner_state(LockPath) of
                alive -> {refused, {locked, LockPath}};
                alive_unverifiable ->
                    {refused, {lock_holder_unverifiable, LockPath}};
                unreadable -> {refused, {lock_content_unreadable, LockPath}};
                stale -> steal_lock(LockPath)
            end;
        {error, R} -> {refused, {lock_error, R}}
    end.

write_lock(Fd, LockPath) ->
    Content = os:getpid() ++ " " ++ self_start_ident(),
    case file:write(Fd, list_to_binary(Content)) of
        ok ->
            put(lock_fd, Fd),
            put(lock_path, LockPath),
            ok;
        {error, R} ->
            _ = file:close(Fd),
            %% 写入失败不留下空 lock 文件（否则后续每次都被判 unreadable 卡死）。
            _ = file:delete(LockPath),
            {refused, {lock_write_failed, R}}
    end.

%% Only reached when lock_owner_state proved the recorded holder is gone;
%% the exclusive re-create is still atomic, so a racing process loses here.
steal_lock(LockPath) ->
    _ = file:delete(LockPath),
    case file:open(LockPath, [write, exclusive]) of
        {ok, Fd} -> write_lock(Fd, LockPath);
        {error, R} -> {refused, {lock_steal_failed, R}}
    end.

lock_path(Dir) -> filename:join([txn_dir(Dir), "lock"]).

%% alive | stale | alive_unverifiable | unreadable.
%% A holder counts as alive only when pid exists AND its start ident matches
%% the recorded one; a pid that exists with a different start ident is a pid
%% reuse and therefore stale. If liveness cannot be determined at all, the
%% caller must refuse (never fail open) and hand the case to a human.
lock_owner_state(LockPath) ->
    case file:read_file(LockPath) of
        {ok, Bin} ->
            case parse_lock_content(string:trim(binary_to_list(Bin))) of
                {pid, PidStr} ->
                    %% legacy bare-pid lock (pre-v5 format): identity cannot
                    %% be proven, so a live pid is unverifiable by design
                    case proc_alive(PidStr) of
                        true -> alive_unverifiable;
                        false -> stale
                    end;
                {pid_ident, PidStr, Ident} ->
                    holder_with_ident(PidStr, Ident);
                unparseable -> unreadable
            end;
        _ -> unreadable
    end.

holder_with_ident(PidStr, Ident) ->
    case proc_alive(PidStr) of
        false -> stale;
        true ->
            case proc_start_ident_of(PidStr) of
                {ok, Ident} -> alive;
                {ok, _OtherIdent} -> stale;  %% pid reuse
                unavailable ->
                    case proc_alive(PidStr) of
                        true -> alive_unverifiable;
                        false -> stale
                    end
            end
    end.

parse_lock_content(S) ->
    %% 只把「第一个空格」作为 pid 与 start ident 的分隔：macOS ps -o lstart=
    %% 的 ident 含空格（如 "Mon Dec 16 10:00:00 2026"），按全部空格切分会只保留
    %% 首 token，导致活跃持有者被误判 stale。
    case string:split(string:trim(S), " ", leading) of
        [P] when P =/= "" ->
            case is_digit_string(P) of
                true -> {pid, P};
                false -> unparseable
            end;
        [P, Rest] when P =/= "", Rest =/= "" ->
            case is_digit_string(P) of
                true -> {pid_ident, P, string:trim(Rest)};
                false -> unparseable
            end;
        _ -> unparseable
    end.

is_digit_string(S) ->
    S =/= "" andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, S).

self_start_ident() ->
    case proc_start_ident_of(os:getpid()) of
        {ok, Ident} -> Ident;
        unavailable -> "ident-unavailable"
    end.

proc_alive(PidStr) ->
    string:trim(os:cmd("ps -p " ++ PidStr ++ " -o pid= 2>/dev/null")) =/= "".

%% Process start identity: macOS "ps -o lstart=", Linux /proc/<pid>/stat
%% field 22 (starttime). If neither can be obtained the caller must treat
%% liveness as undeterminable and refuse.
proc_start_ident_of(PidStr) ->
    case os:type() of
        {unix, darwin} ->
            case os:cmd("ps -o lstart= -p " ++ PidStr ++ " 2>/dev/null") of
                "" -> unavailable;
                Out -> {ok, string:trim(Out)}
            end;
        {unix, _Os} ->
            linux_start_ident(PidStr);
        _ -> unavailable
    end.

linux_start_ident(PidStr) ->
    case file:read_file("/proc/" ++ PidStr ++ "/stat") of
        {ok, Bin} -> linux_start_field(Bin);
        {error, _} -> unavailable
    end.

%% starttime is field 22 of /proc/<pid>/stat; comm (field 2) may contain
%% spaces and parens, so split after the LAST ')'.
linux_start_field(Bin) ->
    Str = binary_to_list(Bin),
    case string:find(Str, ")", trailing) of
        nomatch -> unavailable;
        IdxStr ->
            Skip = length(Str) - length(IdxStr),
            %% Skip 指向 ')' 本身：从其后（Skip + 2）开始，Fields(1) 才是
            %% stat field 3 (state)；starttime = field 22 => element 20。
            Fields = string:split(string:trim(string:substr(Str, Skip + 2)),
                                  " ", all),
            %% Fields(1) is stat field 3 (state); starttime = field 22
            %% => element 20 of Fields
            case length(Fields) >= 20 of
                true -> {ok, lists:nth(20, Fields)};
                false -> unavailable
            end
    end.

release_lock() ->
    case get(lock_path) of
        undefined -> ok;
        P ->
            %% 只删除本进程持有的锁：若锁已被竞争对手（或人工）替换，不能删除
            %% 对方的锁文件。
            Self = os:getpid(),
            Owned =
                case file:read_file(P) of
                    {ok, Bin} ->
                        case parse_lock_content(binary_to_list(Bin)) of
                            {pid_ident, Self, _} -> true;
                            {pid, Self} -> true;
                            _ -> false
                        end;
                    _ -> false
                end,
            case Owned of
                true -> _ = file:delete(P), ok;
                false -> ok
            end
    end.

%% Two independent liveness signals: lsof (a process holds files in the
%% directory) and epmd (the node bound to this directory is still registered).
%% lsof cannot see other users' processes and is absent on minimal hosts; a
%% Journal node always has a distribution name, so epmd is the registry it
%% must appear in. A positive signal refuses; only when neither signal can be
%% evaluated does the guard refuse as unverifiable (never fail open).
live_check(Dir, Ctx) ->
    Beam = live_beam_check(Dir),
    case {Beam, live_node_check(Ctx)} of
        %% lsof saw the holder: keep the documented reason.
        {{refused, {directory_in_use, _}} = Refused, _} -> Refused;
        {_, {refused, _} = Refused} -> Refused;
        {ok, _} -> ok;
        {{refused, lsof_unavailable}, ok} -> ok;
        {{refused, lsof_unavailable}, unknown} ->
            {refused, {liveness_unverifiable, lsof_missing_and_epmd_unreachable}};
        {{refused, _} = Refused, _} -> Refused
    end.

live_beam_check(Dir) ->
    case os:find_executable("lsof") of
        false ->
            {refused, lsof_unavailable};
        Lsof ->
            %% 单引号安全转义路径，防含 ' 的目录破坏 shell 引号。
            Quoted = "'" ++ lists:flatten(string:replace(Dir, "'", "'\\''", all)) ++ "'",
            Out = os:cmd(Lsof ++ " -t +D " ++ Quoted ++ " 2>/dev/null"),
            Self = os:getpid(),
            %% The guard targets a live BEAM. Transient non-BEAM openers
            %% (indexers, backup or antivirus agents reading the directory)
            %% must not turn the offline deploy window into a spurious refusal.
            Foreign = [P || P <- string:split(string:trim(Out), "\n", all),
                            P =/= "", P =/= Self, is_beam(P)],
            case Foreign of
                [] -> ok;
                _ -> {refused, {directory_in_use, Foreign}}
            end
    end.

is_beam(Pid) ->
    string:find(os:cmd("ps -o comm= -p " ++ Pid), "beam") =/= nomatch.

%% ok | {refused, {live_node_registered, Node}} | unknown (epmd unreachable).
%% erl_epmd:names/1 has no timeout of its own; a hung host must not hang the tool.
live_node_check(Ctx) ->
    case bound_node(Ctx) of
        undefined -> unknown;
        Node ->
            [Name, Host] = string:split(atom_to_list(Node), "@"),
            Self = self(),
            _ = spawn(fun() -> Self ! {jnr_epmd_names, erl_epmd:names(Host)} end),
            receive
                {jnr_epmd_names, {ok, Names}} ->
                    case lists:keymember(Name, 1, Names) of
                        true -> {refused, {live_node_registered, Node}};
                        false -> ok
                    end;
                %% No epmd on that host: no distribution node can hold the dir.
                {jnr_epmd_names, {error, econnrefused}} -> ok;
                {jnr_epmd_names, _Other} -> unknown
            after 3000 -> unknown
            end
    end.

bound_node(Ctx) ->
    case parse_config(filename:join([ctx_dir(Ctx), "ra", ctx_uid(Ctx),
                                     "config"])) of
        {ok, #{id := {_, Node}}} when is_atom(Node) -> Node;
        _ -> undefined
    end.

valid_node_name_throw(Name) ->
    case valid_node_name(Name) of
        ok -> ok;
        {refused, R} -> throw({refused, R})
    end.

valid_node_name(Name) when is_list(Name), length(Name) =< ?MAX_NODE_NAME_LEN ->
    %% 与 validate_boot_config.escript check_node/1 同一合同：守卫接受的候选名
    %% 才允许被工具写入，避免 apply 成功后启动守卫拒绝。上限为 BEAM atom 255 字符物理边界。
    case re:run(Name, "^[A-Za-z0-9_-]+@[A-Za-z0-9._-]+$") of
        {match, _} -> ok;
        _ -> {refused, {invalid_node_name, Name}}
    end;
valid_node_name(Name) ->
    {refused, {invalid_node_name, Name}}.

%% ----------------------------------------------------------------------------
%% dat file primitives (streaming CRC, bounded memory)
%% ----------------------------------------------------------------------------
-define(CRC_CHUNK, 8 * 1024 * 1024).

check_dat_crc(Path) ->
    {ok, Fd} = file:open(Path, [read, binary, raw]),
    try
        {ok, FI} = file:read_file_info(Fd),
        Size = FI#file_info.size,
        {ok, <<"RASN", _V:8, StoredCrc:32, _M:32>>} = file:pread(Fd, 0, 13),
        Crc = stream_crc32(Fd, 9, Size),
        case Crc =:= StoredCrc of
            true -> ok;
            false -> {error, crc_mismatch}
        end
    after
        ok = file:close(Fd)
    end.

stream_crc32(_Fd, Offset, End) when Offset >= End -> 0;
stream_crc32(Fd, Offset, End) ->
    Want = erlang:min(?CRC_CHUNK, End - Offset),
    case file:pread(Fd, Offset, Want) of
        {ok, Bin} ->
            stream_crc32_acc(Fd, Offset + byte_size(Bin), End,
                             erlang:crc32(Bin));
        {error, R} -> erlang:error({dat_read_failed, {offset, Offset}, R})
    end.

stream_crc32_acc(_Fd, Offset, End, Acc) when Offset >= End -> Acc;
stream_crc32_acc(Fd, Offset, End, Acc) ->
    Want = erlang:min(?CRC_CHUNK, End - Offset),
    case file:pread(Fd, Offset, Want) of
        {ok, Bin} ->
            stream_crc32_acc(Fd, Offset + byte_size(Bin), End,
                             erlang:crc32(Acc, Bin));
        {error, R} -> erlang:error({dat_read_failed, {offset, Offset}, R})
    end.

dat_meta(Path) ->
    {ok, Fd} = file:open(Path, [read, binary]),
    try
        {ok, <<"RASN", _V:8, _C:32, MetaSize:32>>} = file:pread(Fd, 0, 13),
        {ok, MetaBin} = file:pread(Fd, 13, MetaSize),
        binary_to_term(MetaBin)
    after
        ok = file:close(Fd)
    end.

dat_metas(Files) ->
    [{P, try dat_meta(P) catch _C:_R -> crash end} || P <- Files].

check_all_dat_metas_strict(Dir, Cluster, Target) ->
    Files = ctx_dat_files(load_context(Dir)),
    Bad = lists:filtermap(fun(P) ->
        case try dat_meta(P) catch _C:_R -> crash end of
            #{cluster := Cl} when is_map(Cl) ->
                case maps:keys(Cl) of
                    [{Cluster, Target}] -> false;
                    Keys -> {true, {P, Keys}}
                end;
            Other -> {true, {P, Other}}
        end
    end, Files),
    case Bad of
        [] -> ok;
        _ -> {error, {dat_meta_cluster_mismatch, Bad}}
    end.

check_all_dat_crc(Dir) ->
    Files = ctx_dat_files(load_context(Dir)),
    Bad = [P || P <- Files,
                (try check_dat_crc(P) catch _C:_R -> crash end) =/= ok],
    case Bad of
        [] -> ok;
        _ -> {error, {corrupt_crc_after_apply, Bad}}
    end.

%% --------------------------------------------------------------------------
%% RASN header rewrite: pure domain functions + streaming IO adapter
%% Layout: "RASN"(4) Ver(1) Crc(4) MetaSize(4) MetaBin(MetaSize) Body(rest).
%% Stored Crc is crc32(<<MetaSize:32, MetaBin/binary>> ++ Body).
%% --------------------------------------------------------------------------
patched_meta_bin(OldMetaBin, OldA, NewA) ->
    term_to_binary(replace(binary_to_term(OldMetaBin), OldA, NewA)).

build_varlen_header(Ver, OldCrc, OldMetaSize, OldMetaBin, NewMetaBin, BodySize) ->
    NewMetaSize = byte_size(NewMetaBin),
    Delta = erlang:crc32(<<OldMetaSize:32, OldMetaBin/binary>>) bxor
            erlang:crc32(<<NewMetaSize:32, NewMetaBin/binary>>),
    NewCrc = OldCrc bxor crc_advance(Delta, BodySize),
    {<<"RASN", Ver:8, NewCrc:32, NewMetaSize:32, NewMetaBin/binary>>, NewMetaSize}.

expected_varlen_header(Region, Old, New, BodySize) ->
    <<"RASN", Ver:8, OldCrc:32, OldMetaSize:32, OldMetaBin:OldMetaSize/binary, _/binary>> = Region,
    NewMetaBin = patched_meta_bin(OldMetaBin, list_to_atom(Old), list_to_atom(New)),
    build_varlen_header(Ver, OldCrc, OldMetaSize, OldMetaBin, NewMetaBin, BodySize).

stream_copy_range(_SrcFd, _DstFd, _Offset, Bytes) when Bytes < 0 ->
    erlang:error({invalid_copy_length, Bytes});
stream_copy_range(SrcFd, DstFd, Offset, Bytes) ->
    stream_copy_loop(SrcFd, DstFd, Offset, Bytes).

stream_copy_loop(_SrcFd, _DstFd, _Off, 0) -> ok;
stream_copy_loop(SrcFd, DstFd, Off, Left) ->
    Want = erlang:min(?CRC_CHUNK, Left),
    case file:pread(SrcFd, Off, Want) of
        {ok, Bin} when byte_size(Bin) > 0 ->
            ok = file:write(DstFd, Bin),
            stream_copy_loop(SrcFd, DstFd, Off + byte_size(Bin), Left - byte_size(Bin));
        Other ->
            erlang:error({stream_copy_eof, Off, Left, Other})
    end.

assert_stream_crc(Path, TotalSize, WantCrc) ->
    {ok, Fd} = file:open(Path, [read, binary, raw]),
    try
        Actual = stream_crc32(Fd, 9, TotalSize),
        case Actual =:= WantCrc of
            true -> ok;
            false -> erlang:error({stream_crc_mismatch, Path, WantCrc, Actual})
        end
    after
        ok = file:close(Fd)
    end.

%% Dispatch per dat file on whether MetaBin byte size actually changes: equal
%% Meta size keeps the battle-tested in-place pwrite path; changed Meta size uses
%% atomic streaming snapshot rewrite via a deterministic work-dir temp file.
%% Atomic rename replaces the inode: carry over the original snapshot's uid/gid
%% (best-effort for non-root callers; done BEFORE chmod) and strict permission
%% mode, then let the caller fsync the open fd so metadata is persisted too.
preserve_file_metadata(Path, DstFd, #file_info{mode = Mode, uid = Uid, gid = Gid}) ->
    {ok, #file_info{uid = TUid, gid = TGid}} = file:read_file_info(DstFd),
    case TUid =/= Uid orelse TGid =/= Gid of
        true ->
            _ = try file:change_owner(Path, Uid, Gid)
                catch _:_ -> {error, chown_skipped}
                end,
            ok;
        false -> ok
    end,
    ok = file:change_mode(Path, Mode band 8#7777).

patch_dat_dispatch(Path, Old, New, GateBase, WorkTmp) ->
    {ok, Fd} = file:open(Path, [read, binary, raw]),
    {Ver, OldCrc, MetaSize, FI, MetaBin} =
        try
            {ok, FI0} = file:read_file_info(Fd),
            {ok, <<"RASN", Ver0:8, OldCrc0:32, MetaSize0:32>>} = file:pread(Fd, 0, 13),
            {ok, MB} = file:pread(Fd, 13, MetaSize0),
            {Ver0, OldCrc0, MetaSize0, FI0, MB}
        after
            ok = file:close(Fd)
        end,
    MetaBin2 = patched_meta_bin(MetaBin, Old, New),
    case byte_size(MetaBin2) =:= MetaSize of
        true -> patch_dat_file(Path, Old, New, GateBase);
        false ->
            BodySize = (FI#file_info.size - (13 + MetaSize)),
            patch_dat_varlen(Path, Ver, OldCrc, MetaSize, MetaBin, MetaBin2,
                             BodySize, FI, WorkTmp, GateBase)
    end.

patch_dat_varlen(Path, Ver, OldCrc, OldMetaSize, OldMetaBin, MetaBin2, BodySize, SrcFI, TmpPath, GateBase) ->
    {HeaderBin, _NewMetaSize} =
        build_varlen_header(Ver, OldCrc, OldMetaSize, OldMetaBin, MetaBin2, BodySize),
    <<_:5/binary, NewCrcBin:4/binary, _/binary>> = HeaderBin,
    NewCrcInt = binary:decode_unsigned(NewCrcBin),
    NewTotalSize = byte_size(HeaderBin) + BodySize,
    ok = del_regular_if_exists(TmpPath),
    ok = filelib:ensure_dir(TmpPath),
    {ok, SrcFd} = file:open(Path, [read, binary, raw]),
    try
        fault_gate(GateBase ++ ":pwrite", before),
        {ok, DstFd} = file:open(TmpPath, [write, binary, raw, exclusive]),
        try
            ok = file:write(DstFd, HeaderBin),
            ok = stream_copy_range(SrcFd, DstFd, 13 + OldMetaSize, BodySize),
            ok = preserve_file_metadata(TmpPath, DstFd, SrcFI),
            ok = file:sync(DstFd)
        after
            ok = file:close(DstFd)
        end,
        fault_gate(GateBase ++ ":pwrite", 'after')
    after
        ok = file:close(SrcFd)
    end,
    %% Independent on-disk full-stream verification of the rewritten snapshot
    %% before it is allowed to replace the original via atomic rename.
    ok = assert_stream_crc(TmpPath, NewTotalSize, NewCrcInt),
    ok = file:rename(TmpPath, Path),
    ok = fsync_dir_must(filename:dirname(Path)),
    fault_gate(GateBase ++ ":recheck", before),
    ok = case check_dat_crc(Path) of
             ok -> ok;
             Err -> erlang:error({varlen_post_rename_crc_failed, Path, Err})
         end,
    fault_gate(GateBase ++ ":recheck", 'after'),
    ok.

patch_dat_file(Path, Old, New, GateBase) ->
    {ok, Fd} = file:open(Path, [read, write, raw, binary]),
    try
        {ok, FI} = file:read_file_info(Fd),
        Size = FI#file_info.size,
        {ok, <<"RASN", Ver:8, OldCrc:32, MetaSize:32>>} = file:pread(Fd, 0, 13),
        {ok, MetaBin} = file:pread(Fd, 13, MetaSize),
        %% full input CRC proof, streamed with bounded memory (no skipping)
        ActualCrc = stream_crc32(Fd, 9, Size),
        case ActualCrc =:= OldCrc of
            true -> ok;
            false -> erlang:error({input_crc_mismatch, Path, OldCrc, ActualCrc})
        end,
        Meta = binary_to_term(MetaBin),
        MetaBin2 = term_to_binary(replace(Meta, Old, New)),
        case byte_size(MetaBin2) of
            MetaSize -> ok;
            NewSize ->
                erlang:error({meta_size_changed, Path, MetaSize, NewSize,
                              "equal-length contract violated"})
        end,
        Delta = erlang:crc32(<<MetaSize:32, MetaBin/binary>>)
                bxor erlang:crc32(<<MetaSize:32, MetaBin2/binary>>),
        BodyLen = Size - 13 - MetaSize,
        NewCrc = OldCrc bxor crc_advance(Delta, BodyLen),
        fault_gate(GateBase ++ ":pwrite", before),
        %% single pwrite covering CRC+MetaSize+Meta (offset 5..13+MetaSize)
        ok = file:pwrite(Fd, 5, <<NewCrc:32, MetaSize:32, MetaBin2/binary>>),
        fault_gate(GateBase ++ ":pwrite", 'after'),
        ok = file:sync(Fd),
        ok = post_patch_recheck(Fd, NewCrc, Size, Path, GateBase),
        _ = Ver,
        ok
    after
        ok = file:close(Fd)
    end.

%% After patching, re-verify the FULL new byte stream (offset 9..EOF) against
%% both the freshly stored CRC and the advance-computed expectation.
post_patch_recheck(Fd, NewCrc, Size, Path, GateBase) ->
    fault_gate(GateBase ++ ":recheck", before),
    {ok, <<Stored:32>>} = file:pread(Fd, 5, 4),
    Crc = stream_crc32(Fd, 9, Size),
    case Crc =:= Stored andalso Crc =:= NewCrc of
        true -> ok;
        false -> erlang:error({post_patch_crc_mismatch, Path, NewCrc, Stored, Crc})
    end,
    fault_gate(GateBase ++ ":recheck", 'after'),
    ok.

%% CRC32 is linear over GF(2): new_crc = old_crc XOR advance(delta, N) where
%% delta = crc32(old_prefix) XOR crc32(new_prefix) and N = tail length.
crc_advance(Delta, N) ->
    Map0 = [erlang:crc32(1 bsl I, <<0>>) bxor erlang:crc32(<<0>>)
            || I <- lists:seq(0, 31)],
    apply_map(crc_pow(Map0, N), Delta).

apply_map(Map, X) -> apply_bits(Map, X, 0, 0).
apply_bits(_Map, _X, Bit, Acc) when Bit >= 32 -> Acc;
apply_bits(Map, X, Bit, Acc) ->
    case (X bsr Bit) band 1 of
        1 -> apply_bits(Map, X, Bit + 1, Acc bxor lists:nth(Bit + 1, Map));
        0 -> apply_bits(Map, X, Bit + 1, Acc)
    end.

crc_pow(_Map, 0) -> identity_map();
crc_pow(Map, N) when N > 0 -> crc_pow_iter(Map, N, identity_map()).
crc_pow_iter(_Base, 0, Acc) -> Acc;
crc_pow_iter(Base, N, Acc) ->
    case N band 1 of
        1 -> crc_pow_iter(crc_square(Base), N bsr 1, crc_compose(Acc, Base));
        0 -> crc_pow_iter(crc_square(Base), N bsr 1, Acc)
    end.
crc_square(M) -> crc_compose(M, M).
crc_compose(A, B) -> [apply_map(A, X) || X <- B].
identity_map() -> [1 bsl I || I <- lists:seq(0, 31)].

%% ----------------------------------------------------------------------------
%% dets check (verify gate)
%% ----------------------------------------------------------------------------
check_dets_voted(Dir, Cluster, Target) ->
    MetaPath = filename:join([Dir, "ra", "meta.dets"]),
    case dets:open_file(jnr_verify, [{file, MetaPath}, {access, read},
                                     {repair, false}]) of
        {ok, M} ->
            Rows = dets:foldl(fun(E, A) -> [E | A] end, [], M),
            ok = dets:close(M),
            %% voted_for 允许 undefined（未投票）；其余必须指向目标身份。
            Bad = [V || {_, _, V, _} <- Rows, V =/= {Cluster, Target}, V =/= undefined],
            case Bad of
                [] -> ok;
                _ -> {error, {voted_for_mismatch, Bad}}
            end;
        {error, R} -> {error, {meta_dets_unreadable, R}}
    end.

%% ----------------------------------------------------------------------------
%% identity file check (verify gate)
%% ----------------------------------------------------------------------------
check_identity_file(Dir, Cluster, Uid, Target) ->
    UidBin2 = list_to_binary(Uid),
    case file:read_file(identity_file(Dir, Cluster)) of
        {ok, B} ->
            case binary_to_term(B) of
                #{server_id := {Cluster, Target}, members := [Target],
                  cluster := Cluster, uid := UidBin, schema_version := 1}
                when UidBin =:= UidBin2 -> ok;
                T -> {error, {identity_mismatch, T}}
            end;
        {error, R} -> {error, {identity_unreadable, R}}
    end.

%% ----------------------------------------------------------------------------
%% context loading (the only journal-aware part)
%% ----------------------------------------------------------------------------
load_context(Dir) ->
    case file:list_dir(filename:join(Dir, "ra")) of
        {error, R} -> throw({error, {ra_dir_unreadable, R}});
        {ok, Entries} ->
            Members = [E || E <- Entries, E =/= "wal", E =/= "meta.dets",
                            E =/= "names.dets",
                            E =/= "segment_name_upgrade_marker",
                            filelib:is_dir(filename:join([Dir, "ra", E]))],
            case Members of
                [Uid] -> member_context(Dir, Uid);
                [] -> throw({error, no_member_directory});
                Ms -> throw({refused, {not_single_member, Ms}})
            end
    end.

member_context(Dir, Uid) ->
    {ok, Cfg} = parse_config(filename:join([Dir, "ra", Uid, "config"])),
    Cluster = maps:get(cluster_name, Cfg, undefined),
    Format = read_storage_format(Dir),
    Dats = filelib:wildcard(filename:join([Dir, "ra", Uid, "**", "*.dat"])),
    {ctx, Dir, Uid, Cluster, Format, [Uid], Dats}.

read_storage_format(Dir) ->
    case file:read_file(filename:join(Dir,
                                      ".imboy_journal_storage_format")) of
        {ok, Bin} -> binary_to_list(Bin);
        {error, _} -> "unknown"
    end.

ctx_dir({ctx, D, _, _, _, _, _}) -> D.
ctx_uid({ctx, _, U, _, _, _, _}) -> U.
ctx_cluster({ctx, _, _, C, _, _, _}) -> C.
ctx_storage_format({ctx, _, _, _, F, _, _}) -> F.
ctx_member_dirs({ctx, _, _, _, _, M, _}) -> M.
ctx_dat_files({ctx, _, _, _, _, _, D}) -> D.

ctx_old_node(Ctx) ->
    Dir = ctx_dir(Ctx),
    case config_node_names(Dir, ctx_uid(Ctx)) of
        [N] -> N;
        [] ->
            case identity_node_names(Dir, ctx_cluster(Ctx)) of
                [N] -> N;
                [] -> throw({error, no_current_node_name});
                _ -> throw({error, mixed_identity})
            end;
        _ -> throw({error, mixed_identity})
    end.

parse_config(Path) ->
    case file:read_file(Path) of
        {ok, Bin} ->
            try parse_config_term(Bin) of
                T when is_map(T) -> {ok, T};
                T -> {error, {config_not_map, T}}
            catch
                _C:_R -> {error, config_parse_failed}
            end;
        E -> E
    end.

parse_config_term(Bin) ->
    {ok, Tokens, _} = erl_scan:string(binary_to_list(Bin)),
    {ok, Term} = erl_parse:parse_term(Tokens),
    Term.

%% ----------------------------------------------------------------------------
%% atomic write + fsync helpers
%% ----------------------------------------------------------------------------
atomic_write(Path, Bytes) ->
    Tmp = Path ++ ".rekey-tmp-" ++
          integer_to_list(erlang:unique_integer([positive])),
    fault_gate("tmp_write", before),
    ok = file:write_file(Tmp, Bytes, [sync, exclusive]),
    fault_gate("tmp_write", 'after'),
    ok = file:rename(Tmp, Path),
    fault_gate("dir_sync", before),
    ok = fsync_dir_must(filename:dirname(Path)),
    fault_gate("dir_sync", 'after'),
    ok.

fsync_dir_must(DirPath) ->
    case fsync_dir(DirPath) of
        ok -> ok;
        {error, R} -> erlang:error({dir_sync_failed, DirPath, R})
    end.

%% Persist a directory entry. Some platforms (e.g. macOS) refuse to open a
%% directory fd at all (eisdir); there we fall back to the sync(1) utility,
%% which persists all filesystem buffers including directory entries. Every
%% failure is returned loudly — never silently mapped to success.
fsync_dir(DirPath) ->
    case file:open(DirPath, [read, raw]) of
        {ok, Fd} ->
            R = file:sync(Fd),
            _ = file:close(Fd),
            R;
        {error, eisdir} -> fsync_dir_via_sync_utility();
        {error, R} -> {error, R}
    end.

fsync_dir_via_sync_utility() ->
    case os:find_executable("sync") of
        false -> {error, no_dir_sync_primitive};
        SyncBin ->
            Out = os:cmd(SyncBin ++ " >/dev/null 2>&1 && echo JNR_DIRSYNC_OK"),
            case string:find(Out, "JNR_DIRSYNC_OK") =/= nomatch of
                true -> ok;
                false -> {error, sync_command_failed}
            end
    end.

trim_prefix(S, Prefix) ->
    case string:prefix(S, Prefix) of
        nomatch -> S;
        Rest -> Rest
    end.

replace(L, Old, New) when is_list(L) -> [replace(X, Old, New) || X <- L];
replace(T, Old, New) when is_tuple(T) -> list_to_tuple(replace(tuple_to_list(T), Old, New));
replace(M, Old, New) when is_map(M) ->
    maps:from_list([{replace(K, Old, New), replace(V, Old, New)}
                    || {K, V} <- maps:to_list(M)]);
replace(Old, Old, New) -> New;
replace(X, _Old, _New) -> X.
