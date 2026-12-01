#!/usr/bin/env escript
%%! -noshell +Bd
%% V3 (B09): talk-record legacy source-part SHA-256 proof worker.
%%
%% Bounded worker: claims candidate objects (no direct ledger, no receipt),
%% streams the exact physical object bytes from Garage over a short-window
%% presigned GET (internal endpoint), recomputes SHA-256 + size, and records
%% the receipt via fn_talk_part_proof_record only on an exact match.
%% Fail-closed: mismatch/short-read/IO failure leaves no receipt (the mint
%% path keeps refusing legacy parts without a receipt).
%% DB login must SET ROLE imboy_talk_proof_worker (NOLOGIN, membership-only);
%% runtime never receives these credentials.
%%
%% Env:
%%   TALK_PROOF_PG_HOST/PORT/USER/PASSWORD/DB   worker DB login (role member)
%%   TALK_PROOF_BATCH                optional, default 20, max 200
%%   IMBOY_GARAGE_ENDPOINT           internal S3 endpoint (e.g. http://garage:3900)
%%   IMBOY_GARAGE_BUCKET             private bucket
%%   IMBOY_GARAGE_ACCESS_KEY / IMBOY_GARAGE_SECRET_KEY
main(_) ->
    try
        Root = filename:dirname(filename:dirname(filename:dirname(escript:script_name()))),
        code:add_patha(filename:join(Root, "ebin")),
        Paths = filelib:wildcard(filename:join([Root, "deps", "*", "ebin"])),
        [code:add_patha(P) || P <- Paths, filelib:is_dir(P)],
        {module, epgsql} = code:ensure_loaded(epgsql),
        {module, elib_s3_sign} = code:ensure_loaded(elib_s3_sign),
        {ok, _} = application:ensure_all_started(inets),
        {ok, _} = application:ensure_all_started(crypto),
        {ok, _} = application:ensure_all_started(ssl),
        put(stage, connect),
        {ok, C} = epgsql:connect(
            required("TALK_PROOF_PG_HOST"),
            required("TALK_PROOF_PG_USER"),
            required("TALK_PROOF_PG_PASSWORD"),
            [
                {database, required("TALK_PROOF_PG_DB")},
                {port, list_to_integer(required("TALK_PROOF_PG_PORT"))},
                {ssl, ssl_mode()}
            ]
        ),
        put(stage, identity),
        ok = verify_worker_identity(C),
        {ok, [], []} = epgsql:squery(C, "SET ROLE imboy_talk_proof_worker"),
        put(stage, candidates),
        {ok, _, Rows} = epgsql:equery(
            C,
            "SELECT object_key, sha256, size, storage_namespace, storage_container,"
            " storage_physical_key FROM fn_talk_part_proof_candidates($1)",
            [batch()]
        ),
        put(stage, scan),
        Run = uuid_v4_binary(),
        Garage = #{
            endpoint => env_bin("IMBOY_GARAGE_ENDPOINT"),
            bucket => env_bin("IMBOY_GARAGE_BUCKET"),
            access_key => env_bin("IMBOY_GARAGE_ACCESS_KEY"),
            secret_key => env_bin("IMBOY_GARAGE_SECRET_KEY")
        },
        Results = [prove_one(Row, Garage, Run, C) || Row <- Rows],
        Ok = length([ok || ok <- Results]),
        Fail = length(Results) - Ok,
        ok = epgsql:close(C),
        io:format("TALK_PART_PROOF ok=~p fail=~p~n", [Ok, Fail]),
        case Fail of
            0 -> halt(0);
            _ -> halt(1)
        end
    catch
        _:_ ->
            io:format(standard_error, "TALK_PART_PROOF_FAILED stage=~p~n", [get(stage)]),
            halt(1)
    end.

%% Refuse privileged logins or roles outside the intended membership shape.
verify_worker_identity(C) ->
    Sql =
        "SELECT r.rolname='imboy_talk_proof_worker' AND NOT "
        "(r.rolsuper OR r.rolcreatedb OR r.rolcreaterole OR r.rolreplication OR r.rolbypassrls "
        "OR r.rolinherit) "
        "AND pg_has_role(session_user,'imboy_talk_proof_worker','MEMBER') "
        "AND NOT EXISTS (SELECT 1 FROM pg_roles x WHERE x.rolname IN "
        "('v5_app_runtime','v5_worker','v5_proof') AND pg_has_role(session_user,x.rolname,'MEMBER')) "
        "AND NOT EXISTS (SELECT 1 FROM pg_auth_members m JOIN pg_roles p ON p.oid=m.roleid "
        "WHERE m.member=r.oid AND p.rolname<>'imboy_talk_proof_worker') "
        "FROM pg_roles r WHERE r.rolname=session_user",
    case epgsql:equery(C, Sql, []) of
        {ok, _, [{true}]} -> ok;
        _ -> erlang:error(unsafe_worker_identity)
    end.

%% epgsql equery named-return rows are flat tuples in column order:
%% {object_key, sha256, size, storage_namespace, storage_container, storage_physical_key}
prove_one(Row, Garage, Run, C) ->
    {ObjectKey, DeclaredSha, DeclaredSize, Ns, Container, PhysicalKey} =
        {element(1, Row), element(2, Row), element(3, Row),
            element(4, Row), element(5, Row), element(6, Row)},
    try
        {ok, Digest, Size} = fetch_and_hash(Garage, Ns, Container, PhysicalKey),
        case {Digest, Size} =:= {DeclaredSha, DeclaredSize} of
            true ->
                {ok, _, [{true}]} = epgsql:equery(
                    C,
                    "SELECT fn_talk_part_proof_record($1,$2,$3,$4)",
                    [ObjectKey, Digest, Size, Run]
                ),
                ok;
            false ->
                erlang:error(digest_mismatch)
        end
    catch
        _:_ -> {error, ObjectKey}
    end.

fetch_and_hash(Garage, Ns, Container, PhysicalKey) ->
    Endpoint = maps:get(endpoint, Garage),
    Bucket = storage_bucket(Ns, Container, Garage),
    Url = elib_s3_sign:presign_get(Endpoint, Bucket, PhysicalKey, 60),
    case httpc:request(get, {binary_to_list(Url), []}, [{timeout, 120000}], []) of
        {ok, {{_, 200, _}, _, Body}} when is_binary(Body) ->
            Digest = crypto:hash(sha256, Body),
            Hex = iolist_to_binary([
                io_lib:format("~2.16.0b", [B])
             || <<B>> <= Digest
            ]),
            {ok, Hex, byte_size(Body)};
        {ok, {{_, Code, _}, _, _}} ->
            erlang:error({http_status, Code});
        {error, R} ->
            erlang:error({fetch, R})
    end.

%% Storage namespace → bucket: candidates only expose garage rows; the
%% container column IS the physical bucket for garage roots (single-provider
%% contract, ADR §6). Empty container fails closed.
storage_bucket(_Ns, Container, _Garage) when is_binary(Container), byte_size(Container) > 0 ->
    Container;
storage_bucket(_Ns, _Container, _Garage) ->
    erlang:error(container_unresolved).

required(Name) ->
    case os:getenv(Name) of
        false -> erlang:error({missing_env, Name});
        "" -> erlang:error({missing_env, Name});
        V -> V
    end.

env_bin(Name) ->
    unicode:characters_to_binary(required(Name)).

ssl_mode() ->
    case os:getenv("TALK_PROOF_PG_SSL") of
        "require" -> require;
        Other when is_list(Other) -> list_to_atom(Other)
    end.

batch() ->
    case os:getenv("TALK_PROOF_BATCH") of
        false -> 20;
        V ->
            try list_to_integer(V) of
                N when N >= 1, N =< 200 -> N;
                _ -> 20
            catch
                _:_ -> 20
            end
    end.

uuid_v4_binary() ->
    <<A:32, B:16, _:4, C:12, _:2, D:14, _:2, E:48>> = crypto:strong_rand_bytes(16),
    Variant = (2 bsl 14) bor D,
    iolist_to_binary(
        io_lib:format(
            "~8.16.0b-~4.16.0b-4~3.16.0b-~4.16.0b-~12.16.0b",
            [A, B, C, Variant, E]
        )
    ).
