-module(eb_direct_test_support).
-include_lib("eunit/include/eunit.hrl").
-export([
    with_direct_asset_fixture/1, direct_put/3, upload_canonical/4, assert_owned_direct_download/3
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
    {ok, #{asset_id := AssetId, status := active}} = confirm_direct_fixture(Org, #{
        workspace_id => Ws,
        actor_user_id => Actor,
        conversation_id => Conv,
        object_key => Key,
        attempt_id => Attempt,
        key_ref => eb_asset_it_lib:key_ref(Scope)
    }),
    AssetId.

confirm_direct_fixture(Org, Params) ->
    confirm_direct_fixture(Org, Params, erlang:monotonic_time(millisecond) + 25000).

confirm_direct_fixture(Org, Params, Deadline) ->
    case enterprise_business_facade:confirm_asset(Org, Params) of
        {error, proof_pending} ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(1000),
                    confirm_direct_fixture(Org, Params, Deadline);
                false ->
                    error({asset_proof_timeout, eb_asset_app:session_status(Org, Params)})
            end;
        Result ->
            Result
    end.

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
