-module(eb_direct_test_support).
-include_lib("eunit/include/eunit.hrl").
-export([
    with_direct_asset_fixture/1,
    direct_put/3,
    upload_canonical/4,
    upload_canonical_owned/4,
    assert_owned_direct_download/3,
    record_owned_scan_proof/4,
    record_scan_proof/5
]).

with_direct_asset_fixture(Fun) ->
    PreviousStore = application:get_env(imboy, eb_asset_object_store),
    PreviousRegistry = application:get_env(imboy, attachment_storage_registry),
    PreviousGarage = application:get_env(imboy, garage),
    Namespace = proof_env("EB_TEST_PROOF_NAMESPACE"),
    _ = proof_queue(),
    Endpoint = proof_env("W202_GARAGE_ENDPOINT"),
    Bucket = proof_env("W202_GARAGE_BUCKET"),
    #{roots := Roots, upload_namespaces := Uploads} = Registry = attachment_storage:registry(),
    OwnedRoot = #{
        driver => <<"garage">>, namespace => Namespace, endpoint => Endpoint, container => Bucket
    },
    Garage = #{
        endpoint => Endpoint,
        bucket => Bucket,
        region => <<"garage">>,
        access_key => proof_env("W202_GARAGE_ACCESS_KEY"),
        secret_key => proof_env("W202_GARAGE_SECRET_KEY")
    },
    try
        ok = application:set_env(imboy, garage, Garage),
        ok = application:set_env(imboy, attachment_storage_registry, Registry#{
            roots => Roots#{Namespace => OwnedRoot},
            upload_namespaces => Uploads#{<<"enterprise">> => Namespace}
        }),
        ok = application:set_env(imboy, eb_asset_object_store, garage),
        Fun()
    after
        eb_pg_test_fixture:restore_asset_store(PreviousStore),
        restore_env(attachment_storage_registry, PreviousRegistry),
        restore_env(garage, PreviousGarage)
    end.

restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore_env(Key, undefined) -> application:unset_env(imboy, Key).

proof_env(Key) ->
    case os:getenv(Key) of
        V when is_list(V), V =/= [] -> list_to_binary(V);
        _ -> error(owned_eb_proof_worker_required)
    end.

proof_queue() ->
    Queue = binary_to_list(proof_env("EB_TEST_PROOF_QUEUE")),
    case filename:pathtype(Queue) =:= absolute andalso filelib:is_dir(Queue) of
        true -> Queue;
        false -> error(owned_eb_proof_worker_required)
    end.

direct_put(Url, Headers, Payload) ->
    case
        httpc:request(
            put,
            {binary_to_list(Url), Headers, "text/plain", Payload},
            [{timeout, 30000}, {autoredirect, false}],
            [{body_format, binary}]
        )
    of
        {ok, {{_, Status, _}, _, _}} ->
            ?assert(Status >= 200 andalso Status < 300);
        _ ->
            error(owned_direct_upload_failed)
    end.

%% The standalone Garage journey retains its controlled receipt fixture.
upload_canonical(Scope, Actor, Payload, Hash) ->
    upload_with_proof(Scope, Actor, Payload, Hash, fun record_scan_proof/5).

%% Nightly scope checks use the independent proof worker, not the receipt fixture.
upload_canonical_owned(Scope, Actor, Payload, Hash) ->
    upload_with_proof(Scope, Actor, Payload, Hash, fun(Org, Ws, Conv, Key, _Hash) ->
        record_owned_scan_proof(Org, Ws, Conv, Key)
    end).

upload_with_proof(Scope, Actor, Payload, Hash, Record) ->
    Conv = maps:get(conversation_id, Scope),
    {Org, Ws} = eb_asset_it_lib:tenant(Scope),
    {ok, #{
        object_key := Key,
        attempt_id := Attempt,
        upload := #{url := Url, required_headers := RequiredHeaders}
    }} = eb_asset_it_lib:facade_presign(Scope, Actor, #{
        conversation_id => Conv,
        mime => <<"text/plain">>,
        size_bytes => byte_size(Payload),
        object_hash => Hash,
        client_upload_id => elib_uuid:gen_v7(),
        operation => <<"register">>
    }),
    Headers = [{binary_to_list(K), binary_to_list(V)} || {K, V} <- maps:to_list(RequiredHeaders)],
    ok = direct_put(Url, Headers, Payload),
    {ok, #{asset_id := AssetId, status := active}} = confirm_direct_fixture(
        Org,
        #{
            workspace_id => Ws,
            actor_user_id => Actor,
            conversation_id => Conv,
            object_key => Key,
            attempt_id => Attempt,
            key_ref => eb_asset_it_lib:key_ref(Scope)
        },
        Hash,
        Record
    ),
    AssetId.

confirm_direct_fixture(Org, Params, Hash, Record) ->
    confirm_direct_fixture(Org, Params, Hash, Record, erlang:monotonic_time(millisecond) + 25000).

confirm_direct_fixture(Org, Params, Hash, Record, Deadline) ->
    case enterprise_business_facade:confirm_asset(Org, Params) of
        {error, proof_pending} ->
            ok = Record(
                Org,
                maps:get(workspace_id, Params),
                maps:get(conversation_id, Params),
                maps:get(object_key, Params),
                Hash
            ),
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(100),
                    confirm_direct_fixture(Org, Params, Hash, Record, Deadline);
                false ->
                    error({asset_proof_timeout, eb_asset_app:session_status(Org, Params)})
            end;
        Result ->
            Result
    end.

%% The owned relay runs the production scanner under its own restricted DB
%% login. The application EUnit process only queues the reserved asset ID.
record_owned_scan_proof(Org, Ws, Conv, Key) ->
    Queue = proof_queue(),
    AssetId = elib_pg:with_tx(fun(C) -> proof_asset(C, Org, Ws, Conv, Key) end),
    Job = filename:join(Queue, integer_to_list(AssetId)),
    case filelib:is_regular(Job ++ ".exit") of
        true ->
            ok;
        false ->
            ok = file:write_file(Job ++ ".tmp", <<>>, [exclusive]),
            ok = file:rename(Job ++ ".tmp", Job ++ ".request")
    end,
    await_owned_proof(Job ++ ".exit", erlang:monotonic_time(millisecond) + 12000).

await_owned_proof(Path, Deadline) ->
    case file:read_file(Path) of
        {ok, <<"0\n">>} ->
            ok;
        {ok, _} ->
            error(owned_eb_proof_worker_failed);
        {error, enoent} ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(100),
                    await_owned_proof(Path, Deadline);
                false ->
                    error(owned_eb_proof_worker_timeout)
            end;
        {error, Reason} ->
            error({owned_eb_proof_worker_result, Reason})
    end.

proof_asset(C, Org, Ws, Conv, Key) ->
    {ok, [#{<<"asset_id">> := AssetId}]} = elib_pg:query(
        C,
        <<
            "SELECT l.asset_id FROM enterprise_asset_direct_link l"
            " WHERE l.organization_id=$1 AND l.workspace_id=$2"
            " AND l.conversation_id=$3 AND l.object_key=$4"
            " AND l.binding_state='reserved' LIMIT 1"
        >>,
        [Org, Ws, Conv, Key]
    ),
    AssetId.

%% Controlled race fixtures pin an exact proof fence in the test transaction.
record_scan_proof(Org, Ws, Conv, Key, Hash) ->
    elib_pg:with_tx(fun(C) ->
        AssetId = proof_asset(C, Org, Ws, Conv, Key),
        {ok, _} = elib_pg:query(C, <<"SET LOCAL ROLE eb_direct_proof_worker">>, []),
        {ok, [#{<<"ok">> := true}]} = elib_pg:query(
            C,
            <<
                "SELECT fn_eb_direct_record_scan($1,p.fence,$2,$3,$4) AS ok"
                " FROM fn_eb_direct_scan_projection($1) p"
            >>,
            [
                AssetId,
                Hash,
                string:lowercase(attachment_content_receipt:ruleset_digest()),
                erlang:system_time(second) + 300
            ]
        ),
        ok
    end).

assert_owned_direct_download(Location, Expected, ExpectedHash) ->
    {ok, Endpoint} = elib_oss:client_endpoint(),
    Authority = [scheme, host, port],
    Parsed = uri_string:parse(Location),
    ?assertEqual(maps:with(Authority, uri_string:parse(Endpoint)), maps:with(Authority, Parsed)),
    ?assertEqual(false, maps:is_key(userinfo, Parsed)),
    ?assertEqual(false, maps:is_key(fragment, Parsed)),
    Query = uri_string:dissect_query(maps:get(query, Parsed)),
    [Expiry] = proplists:get_all_values(<<"X-Amz-Expires">>, Query),
    TTL = binary_to_integer(Expiry),
    ?assert(TTL > 0 andalso TTL =< 60),
    [Signature] = proplists:get_all_values(<<"X-Amz-Signature">>, Query),
    ?assertEqual(64, byte_size(Signature)),
    {Status, Bytes} = direct_get(Location),
    ?assertEqual(200, Status),
    ?assertEqual(Expected, Bytes),
    ?assertEqual(ExpectedHash, eb_asset_content:sha256_hex(Bytes)),
    Unsigned = uri_string:recompose(maps:remove(query, Parsed)),
    {UnsignedStatus, _} = direct_get(Unsigned),
    ?assertEqual(403, UnsignedStatus).

direct_get(Url) ->
    case
        httpc:request(
            get,
            {binary_to_list(Url), []},
            [{timeout, 10000}, {autoredirect, false}],
            [{body_format, binary}]
        )
    of
        {ok, {{_, Status, _}, _, Body}} -> {Status, Body};
        _ -> error(owned_direct_download_failed)
    end.
