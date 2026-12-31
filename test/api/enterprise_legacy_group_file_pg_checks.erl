%%% Synthetic legacy metadata with real Garage bytes; no existing databases.
-module(enterprise_legacy_group_file_pg_checks).
-export([run/0]).
-include_lib("eunit/include/eunit.hrl").
-define(S, intbe02_http_support).

legacy_group_file_test_() ->
    {timeout, 900, fun() -> isolated_pg_fixture:run_with_journal(fun run/0) end}.

run() ->
    {ok, _} = application:ensure_all_started(inets),
    ok = ?S:declare_real_garage(#{
        endpoint => env("IMBOY_TEST_ENDPOINT"),
        bucket => <<"synthetic-enterprise-assets">>,
        region => <<"garage">>,
        access_key => env("IMBOY_TEST_ACCESS"),
        secret_key => env("IMBOY_TEST_SECRET"),
        key_prefix => <<>>
    }),
    H = ?S:setup_all(),
    Bytes =
        try
            configure(H),
            legacy_journey(H)
        after
            ok = ?S:teardown_all(H)
        end,
    save_proof(Bytes).

configure(#{conn := C, port := Port}) ->
    application:set_env(imboy, jwt_key, <<"synthetic-legacy-file-gateway-secret">>),
    application:set_env(
        imboy,
        base_url,
        iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port)])
    ),
    ok = ?S:sql_exec(
        C,
        <<"INSERT INTO group_member_generation(group_id,user_id,generation_no,start_seq) VALUES (995301,995011,1,1)">>
    ).

legacy_journey(#{conn := C}) ->
    Bytes = <<"synthetic legacy enterprise file bytes">>,
    Name = <<"legacy-report.txt">>,
    {ok, OldUrl, FileKey} = elib_oss:upload(Bytes, Name, #{mime_type => <<"text/plain">>}),
    ObjectKey = <<FileKey/binary, "/", Name/binary>>,
    Bucket = elib_oss:get_bucket(<<"group">>),
    try
        FileId = seed_legacy(C, FileKey, Name, OldUrl, ObjectKey, Bytes),
        ?assertEqual({error, not_found}, group_file_logic:download(FileId, 995011)),
        run_original_backfill(C),
        #{
            <<"group_file_id">> := FileId,
            <<"anchor_msg_id">> := null,
            <<"anchor_conv_seq">> := null
        } = ?S:one(
            C,
            <<"SELECT group_file_id,anchor_msg_id,anchor_conv_seq FROM attachment WHERE path=$1">>,
            [ObjectKey]
        ),
        {ok, Url} = group_file_logic:download(FileId, 995011),
        Ttl = signed_ttl(Url, Bucket, ObjectKey),
        ?assertEqual({200, Bytes}, gateway_get(Url)),
        ?assertEqual({error, not_member}, group_file_logic:download(FileId, 995021)),
        assert_unknown_file(C, Name, Bytes),
        {ok, _} = organization_member_logic:suspend(995001, 995101, 995011),
        ?assertEqual({error, not_member}, group_file_logic:download(FileId, 995011)),
        %% V3: revocation blocks renewal immediately. Existing object URLs
        %% retain their signed lifetime (at most 120 seconds).
        ?assertEqual({200, Bytes}, gateway_get(Url)),
        timer:sleep((Ttl + 3) * 1000),
        assert_expired(Url),
        {ok, _} = organization_member_logic:restore(995001, 995101, 995011),
        {ok, Renewed} = group_file_logic:download(FileId, 995011),
        ?assert(Url =/= Renewed),
        RenewedTtl = signed_ttl(Renewed, Bucket, ObjectKey),
        ?assertEqual({200, Bytes}, gateway_get(Renewed)),
        ok = group_file_logic:delete(FileId, 995011),
        ?assertEqual({error, not_found}, group_file_logic:download(FileId, 995011)),
        timer:sleep((RenewedTtl + 3) * 1000),
        assert_expired(Renewed),
        Bytes
    after
        ok = elib_oss:delete_object(Bucket, ObjectKey)
    end.

seed_legacy(C, FileKey, Name, OldUrl, ObjectKey, Bytes) ->
    {ok, FileId} = group_file_repo:insert(file_data(FileKey, Name, OldUrl, Bytes)),
    %% Pre-108 legacy row shape: anchors/link absent; no current upload helper.
    ok = attachment_ds:save(C, elib_dt:now(), 995011, [
        #{
            <<"file_hash256">> => binary:encode_hex(erlang:md5(Bytes)),
            <<"mime_type">> => <<"text/plain">>,
            <<"name">> => Name,
            <<"path">> => ObjectKey,
            <<"url">> => OldUrl,
            <<"size">> => byte_size(Bytes),
            <<"scope">> => <<"group">>,
            <<"scope_ref">> => <<"995301">>
        }
    ]),
    #{<<"group_file_id">> := null} = ?S:one(
        C,
        <<"SELECT group_file_id FROM attachment WHERE path=$1">>,
        [ObjectKey]
    ),
    FileId.

file_data(FileKey, Name, Url, Bytes) ->
    #{
        group_id => 995301,
        file_id => FileKey,
        file_name => Name,
        file_size => byte_size(Bytes),
        file_type => <<"text/plain">>,
        file_category => <<"document">>,
        file_url => Url,
        file_hash => binary:encode_hex(erlang:md5(Bytes)),
        uploader_id => 995011,
        download_count => 0,
        status => 1,
        created_at => elib_dt:now(),
        updated_at => elib_dt:now()
    }.

run_original_backfill(C) ->
    {ok, Sql} = file:read_file("priv/migrations/00000108_group_attachment_anchor.up.sql"),
    %% Use both original DML statements; latest schema already has the columns.
    {match, [[Link], [Chat]]} = re:run(
        Sql,
        <<"UPDATE public\\.attachment[\\s\\S]*?;">>,
        [global, {capture, first, binary}]
    ),
    ok = ?S:sql_exec(C, Link),
    ok = ?S:sql_exec(C, Chat).

assert_unknown_file(C, Name, Bytes) ->
    {ok, UnknownId} = group_file_repo:insert(
        file_data(
            <<"synthetic-unknown-legacy-key">>, Name, <<"https://invalid.example/legacy">>, Bytes
        )
    ),
    %% No matching attachment metadata: never fall back to the old bare URL.
    ?assertEqual({error, not_found}, group_file_logic:download(UnknownId, 995011)),
    #{<<"n">> := 0} = ?S:one(
        C,
        <<"SELECT count(*) AS n FROM attachment WHERE group_file_id=$1">>,
        [UnknownId]
    ).

signed_ttl(Url, Bucket, ObjectKey) ->
    Origin = [scheme, host, port],
    Expected = uri_string:parse(env("IMBOY_TEST_ENDPOINT")),
    #{query := Query, path := Path} = Parsed = uri_string:parse(Url),
    ?assertEqual(maps:with(Origin, Expected), maps:with(Origin, Parsed)),
    ?assertEqual(<<"/", Bucket/binary, "/", ObjectKey/binary>>, uri_string:percent_decode(Path)),
    Params = uri_string:dissect_query(Query),
    [Raw] = [V || {K, V} <- Params, string:lowercase(K) =:= <<"x-amz-expires">>],
    Ttl = binary_to_integer(Raw),
    ?assert(Ttl > 0 andalso Ttl =< 120),
    Ttl.

assert_expired(Url) ->
    {Status, Body} = gateway_get(Url),
    ?assertEqual(400, Status),
    ?assert(binary:match(Body, <<"<Code>InvalidRequest</Code>">>) =/= nomatch),
    Expired = <<"<Message>Bad request: Date is too old</Message>">>,
    ?assert(binary:match(Body, Expired) =/= nomatch).

gateway_get(Url) ->
    {ok, {{_, Status, _}, _, Body}} = httpc:request(
        get,
        {binary_to_list(Url), []},
        [{autoredirect, false}, {timeout, 10000}],
        [{body_format, binary}]
    ),
    {Status, Body}.

env(Name) ->
    case os:getenv(Name) of
        false -> error({missing_garage_env, Name});
        "" -> error({missing_garage_env, Name});
        Value -> list_to_binary(Value)
    end.

save_proof(Bytes) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false -> ok;
        Dir -> write_proof(Dir, Bytes)
    end.

write_proof(Dir, Bytes) ->
    Path = filename:join(Dir, "legacy-file-oracle.json"),
    ok = file:write_file(
        Path,
        jsone:encode(#{
            status => <<"PASS">>,
            synthetic_legacy_only => true,
            original_migration_dml => true,
            real_garage_bytes => byte_size(Bytes),
            content_sha256 => eb_asset_content:sha256_hex(Bytes),
            unknown_metadata_denied => true,
            renewal_denied_and_signed_urls_expired => true,
            encrypted_legacy_objects_verified => false,
            production_verified => false
        })
    ).
