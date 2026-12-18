-module(eb_direct_test_support).
-include_lib("eunit/include/eunit.hrl").
-export([
    with_direct_asset_fixture/1,
    direct_put/3,
    upload_canonical/4,
    assert_owned_direct_download/3,
    record_scan_proof/5
]).

with_direct_asset_fixture(Fun) ->
    PreviousStore = application:get_env(imboy, eb_asset_object_store),
    PreviousRegistry = application:get_env(imboy, attachment_storage_registry),
    Namespace =
        case os:getenv("EB_TEST_PROOF_NAMESPACE") of
            V when is_list(V), V =/= [] -> list_to_binary(V);
            _ -> error(owned_eb_proof_worker_required)
        end,
    #{roots := Roots, upload_namespaces := Uploads} = Registry = attachment_storage:registry(),
    #{endpoint := Endpoint, bucket := Bucket} = elib_oss:garage_config(),
    OwnedRoot = #{
        driver => <<"garage">>, namespace => Namespace, endpoint => Endpoint, container => Bucket
    },
    try
        ok = application:set_env(imboy, attachment_storage_registry, Registry#{
            roots => Roots#{Namespace => OwnedRoot},
            upload_namespaces => Uploads#{<<"enterprise">> => Namespace}
        }),
        ok = application:set_env(imboy, eb_asset_object_store, garage),
        Fun()
    after
        eb_pg_test_fixture:restore_asset_store(PreviousStore),
        case PreviousRegistry of
            {ok, Saved} -> application:set_env(imboy, attachment_storage_registry, Saved);
            undefined -> application:unset_env(imboy, attachment_storage_registry)
        end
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

%% Retain the owned frozen root through upload, read, and scope cleanup.
%% A05 uses the production direct upload and proof path against owned Garage.
upload_canonical(Scope, Actor, Payload, Hash) ->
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
        Hash
    ),
    AssetId.

confirm_direct_fixture(Org, Params, Hash) ->
    confirm_direct_fixture(
        Org, Params, Hash, erlang:monotonic_time(millisecond) + 25000
    ).

confirm_direct_fixture(Org, Params, Hash, Deadline) ->
    case enterprise_business_facade:confirm_asset(Org, Params) of
        {error, proof_pending} ->
            ok = record_scan_proof(Org, Params, Hash),
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(100),
                    confirm_direct_fixture(Org, Params, Hash, Deadline);
                false ->
                    error({asset_proof_timeout, eb_asset_app:session_status(Org, Params)})
            end;
        Result ->
            Result
    end.

%% Test-owned equivalent of the independent proof worker: after the winner is
%% finalized, record the scan proof the bind stage requires.
record_scan_proof(Org, Params, Hash) ->
    Ws = maps:get(workspace_id, Params),
    Conv = maps:get(conversation_id, Params),
    Key = maps:get(object_key, Params),
    record_scan_proof(Org, Ws, Conv, Key, Hash).

record_scan_proof(Org, Ws, Conv, Key, Hash) ->
    elib_pg:with_tx(fun(C) ->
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
