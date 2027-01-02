-module(talk_record_playback_parts_tests).
-include_lib("eunit/include/eunit.hrl").

parts_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        ?_test(begin
            {ok, Payload} = talk_record_playback_parts:open(7, 8),
            ?assertEqual(<<"8">>, maps:get(<<"record_id">>, Payload)),
            [P] = maps:get(<<"parts">>, Payload),
            ?assertEqual(0, maps:get(<<"seq">>, P)),
            ?assertMatch(<<"https://", _/binary>>, maps:get(<<"url">>, P)),
            Ticket = test_ticket(7, 8),
            ?assertMatch({ok, _}, talk_record_playback_parts:metadata(7, 8, Ticket, 0)),
            ?assertMatch({error, _}, talk_record_playback_parts:metadata(9, 8, Ticket, 0)),
            ?assertMatch({error, _}, talk_record_playback_parts:metadata(7, 9, Ticket, 0)),
            ?assertMatch({error, _}, talk_record_playback_parts:metadata(7, 8, Ticket, 1)),
            ?assertNot(erlang:function_exported(talk_record_playback_parts, with_source, 5)),
            meck:expect(elib_pg, query, fun(_, _) -> {ok, []} end),
            ?assertEqual(
                {error, playback_media_unavailable},
                talk_record_playback_parts:recheck(7, 8, Ticket, 0)
            ),
            meck:expect(elib_pg, query, fun(_, _) -> {ok, [#{<<"id">> => 22}]} end),
            %% 附件仍存活（lifecycle_state='live'）→ 受控分片重验通过。
            ?assertEqual(ok, talk_record_playback_parts:recheck(7, 8, Ticket, 0)),
            meck:expect(talk_record_assembly_logic, confirmed_parts_tx, fun(_, _) -> {ok, []} end),
            ?assertMatch({error, _}, talk_record_playback_parts:metadata(7, 8, Ticket, 0)),
            ?assertMatch({error, _}, talk_record_playback_parts:open(7, 8)),
            meck:expect(talk_record_content_common, visible_or_404, fun(_, _) ->
                {error, not_found}
            end),
            ?assertMatch({error, _}, talk_record_playback_parts:metadata(7, 8, Ticket, 0)),
            ?assertMatch({error, _}, talk_record_playback_parts:open(7, 8))
        end)
    end}.

%% V3（B01 §1/B08）：POST /:id/playback/parts 必须直接下发 presigned S3 GET
%% （播放器直连；同源 ticket URL 的 GET 只回 JSON 信封，不可直接播放）。
v3_direct_parts_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        ?_test(begin
            {ok, Payload} = talk_record_playback_parts:open(7, 8),
            ?assertEqual(<<"8">>, maps:get(<<"record_id">>, Payload)),
            ?assert(is_integer(maps:get(<<"expires_at">>, Payload))),
            ?assert(is_integer(maps:get(<<"expiry">>, Payload))),
            [P] = maps:get(<<"parts">>, Payload),
            ?assertEqual(0, maps:get(<<"seq">>, P)),
            Url = maps:get(<<"url">>, P),
            ?assertEqual(<<"https://s3.example.invalid/b/part?sig=z">>, Url),
            ?assertEqual(nomatch, binary:match(Url, <<"/playback/parts/">>)),
            %% 签发失败 fail-closed：不下发不可播放 URL。
            meck:expect(attachment_client_presign, presign_frozen, fun(_, _) ->
                {error, signing_credentials_unavailable}
            end),
            ?assertEqual(
                {error, playback_media_unavailable},
                talk_record_playback_parts:open(7, 8)
            )
        end)
    end}.

edge_target_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        ?_test(begin
            meck:new(attachment_storage_garage, [passthrough, no_link]),
            try
                meck:expect(elib_pg, query, fun(_, _, _) ->
                    {ok, [winner_row()]}
                end),
                meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) -> ok end),
                meck:expect(attachment_storage, frozen_location, fun(_, _) ->
                    {ok, #{driver => garage}}
                end),
                meck:expect(attachment_storage_garage, presign_snapshot, fun(_, _) ->
                    {ok, <<"signed">>}
                end),
                Ticket = test_ticket(7, 8),
                ?assertMatch(
                    {ok, {verified_part, <<"signed">>, 5, _}},
                    talk_record_playback_parts:edge_target(Ticket, 0)
                ),
                ?assertMatch({error, _}, talk_record_playback_parts:edge_target(Ticket, 1)),
                ?assertMatch({error, _}, talk_record_playback_parts:edge_target(<<"bad">>, 0)),
                %% V3（B09）：winner 台账无账 → legacy 分片必须持可信 SHA-256
                %% proof receipt——无 receipt → fail-closed part_proof_required。
                meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) ->
                    {error, not_confirmed}
                end),
                meck:expect(elib_pg, query, fun(_, Sql, _) ->
                    cond_gate(Sql, no_receipt)
                end),
                ?assertMatch(
                    {error, part_proof_required},
                    talk_record_playback_parts:edge_target(Ticket, 0)
                ),
                %% 有 receipt：legacy 分片可信晋升
                meck:expect(elib_pg, query, fun(_, Sql, _) ->
                    cond_gate(Sql, with_receipt)
                end),
                ?assertMatch(
                    {ok, {verified_part, <<"signed">>, 5, _}},
                    talk_record_playback_parts:edge_target(Ticket, 0)
                ),
                %% direct 账本有账（direct=true）→ 不走 legacy receipt 门
                meck:expect(elib_pg, query, fun(_, Sql, _) ->
                    cond_gate(Sql, direct_ledger)
                end),
                ?assertMatch({error, _}, talk_record_playback_parts:edge_target(Ticket, 0)),
                meck:expect(talk_record_content_common, visible_or_404, fun(_, _) ->
                    {error, not_found}
                end),
                ?assertMatch({error, _}, talk_record_playback_parts:edge_target(Ticket, 0))
            after
                meck:unload([attachment_storage_garage])
            end
        end)
    end}.

%% query/3 SQL 形态分发（winner 位置 / direct-absence / proof receipt）。
winner_row() ->
    #{
        <<"path">> => <<"private-key">>,
        <<"file_hash256">> => <<"aa">>,
        <<"size">> => 5
    }.
cond_gate(Sql, no_receipt) ->
    case binary:match(Sql, <<"FROM attachment WHERE id">>) of
        nomatch ->
            case binary:match(Sql, <<"attachment_talk_part_proof">>) of
                nomatch -> {ok, [#{<<"direct">> => false}]};
                _ -> {ok, []}
            end;
        _ ->
            {ok, [winner_row()]}
    end;
cond_gate(Sql, with_receipt) ->
    case binary:match(Sql, <<"FROM attachment WHERE id">>) of
        nomatch ->
            case binary:match(Sql, <<"attachment_talk_part_proof">>) of
                nomatch -> {ok, [#{<<"direct">> => false}]};
                _ -> {ok, [{1}]}
            end;
        _ ->
            {ok, [winner_row()]}
    end;
cond_gate(Sql, direct_ledger) ->
    case binary:match(Sql, <<"FROM attachment WHERE id">>) of
        nomatch -> {ok, [#{<<"direct">> => true}]};
        _ -> {ok, [winner_row()]}
    end.

stream_revocation_test_() ->
    {setup, fun stream_setup/0, fun stream_cleanup/1, fun(_) ->
        ?_test(begin
            put(sent, []),
            put(revoked, false),
            Ticket = test_ticket(7, 8),
            Req = #{
                method => <<"GET">>,
                bindings => #{id => <<"8">>, seq => <<"0">>},
                qs => <<"ticket=", Ticket/binary>>,
                headers => #{}
            },
            {ok, _, _} = talk_record_playback_parts_handler:init(
                Req#{method => <<"HEAD">>},
                #{current_uid => 7, action => part}
            ),
            ?assertEqual(0, meck:num_calls(attachment_derived_artifact, with_live_spool, '_')),
            %% 416 语义保留在 HEAD Range 探测（GET 一律回 mint 信封）。
            {ok, Bad, _} = talk_record_playback_parts_handler:init(
                Req#{
                    method => <<"HEAD">>,
                    headers => #{<<"range">> => <<"bytes=999999-">>}
                },
                #{current_uid => 7, action => part}
            ),
            ?assertEqual(416, maps:get(status, Bad)),
            ?assertEqual(0, meck:num_calls(attachment_derived_artifact, with_live_spool, '_')),
            %% V3 下载直连（B01 §1）：GET 逐请求 recheck → 直签 presigned
            %% GET，200 JSON 信封 {url, expires_at(unix 秒), method} + 有界
            %% metadata（size/sha256）；不再 302 边缘。
            meck:expect(elib_pg, query, fun(_, _, _) ->
                {ok, [#{<<"path">> => <<"part-key">>}]}
            end),
            meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) -> ok end),
            meck:expect(attachment_storage, frozen_location, fun(_, _) ->
                {ok, #{
                    driver => garage,
                    container => <<"imboy">>,
                    key => <<"part-key">>,
                    garage_config => #{}
                }}
            end),
            meck:expect(attachment_client_presign, presign_frozen, fun(_Loc, Ttl) ->
                ?assert(Ttl =< 120),
                {ok, <<"https://s3.example.invalid/b/part?sig=z">>,
                    erlang:system_time(second) + Ttl}
            end),
            {ok, Minted, _} = talk_record_playback_parts_handler:init(
                Req, #{current_uid => 7, action => part}
            ),
            MintEnvelope = jsone:decode(maps:get(response_body, Minted)),
            MintPayload = maps:get(<<"payload">>, MintEnvelope),
            ?assertEqual(
                <<"https://s3.example.invalid/b/part?sig=z">>, maps:get(<<"url">>, MintPayload)
            ),
            ?assertEqual(<<"GET">>, maps:get(<<"method">>, MintPayload)),
            ?assert(is_integer(maps:get(<<"expires_at">>, MintPayload))),
            ?assert(is_integer(maps:get(<<"size">>, MintPayload))),
            ?assert(is_binary(maps:get(<<"sha256">>, MintPayload))),
            ?assertEqual(0, meck:num_calls(attachment_derived_artifact, with_live_spool, '_')),
            put(revoked, true),
            {ok, Denied, _} = talk_record_playback_parts_handler:init(
                Req, #{current_uid => 7, action => part}
            ),
            ?assertEqual(403, maps:get(status, Denied))
        end)
    end}.

stream_setup() ->
    Previous = setup(),
    try
        ok = stream_setup_owned(),
        Previous
    catch
        Class:Reason:Stack ->
            stream_cleanup(Previous),
            erlang:raise(Class, Reason, Stack)
    end.

stream_setup_owned() ->
    Bytes = binary:copy(<<"a">>, 150000),
    Parts = [
        #{
            <<"id">> => 11,
            <<"seq">> => 0,
            <<"attachment_id">> => 22,
            <<"sha256">> => binary:encode_hex(crypto:hash(sha256, Bytes), lowercase),
            <<"byte_size">> => byte_size(Bytes),
            <<"start_ms">> => 0,
            <<"end_ms">> => 1000
        }
    ],
    M = talk_record_assembly_logic:build_manifest(1, Parts),
    application:set_env(imboy, parts_test_manifest_hash, maps:get(<<"manifest_hash">>, M)),
    meck:expect(talk_record_assembly_logic, find_tx, fun(_, _) ->
        {ok, #{
            <<"capture_id">> => 1,
            <<"manifest_hash">> => maps:get(<<"manifest_hash">>, M),
            <<"segments">> => maps:get(<<"parts">>, M)
        }}
    end),
    meck:expect(talk_record_assembly_logic, confirmed_parts_tx, fun(_, _) -> {ok, Parts} end),
    meck:expect(talk_record_ds, capabilities, fun() -> #{<<"max_part_bytes">> => 200000} end),
    meck:expect(attachment_derived_artifact, with_live_spool, fun(22, _, F) ->
        attachment_upload_spool:with_source(Bytes, F)
    end),
    meck:expect(talk_record_content_common, visible_or_404, fun(_, _) ->
        case get(revoked) of
            true -> {error, not_found};
            _ -> {ok, #{<<"acl_revision">> => 1, <<"media_status">> => <<"assembling">>}}
        end
    end),
    meck:new(cowboy_req, [passthrough, unstick, no_link]),
    meck:expect(cowboy_req, reply, fun(Status, H, B, Req) ->
        Req#{status => Status, headers => H, response_body => B}
    end),
    meck:expect(cowboy_req, stream_reply, fun(Status, H, Req) ->
        Req#{status => Status, headers => H}
    end),
    meck:expect(cowboy_req, stream_body, fun(B, _, _) ->
        put(sent, [B | get(sent)]),
        put(revoked, true),
        ok
    end),
    ok.

stream_cleanup(Previous) ->
    try
        catch meck:unload(cowboy_req)
    after
        cleanup(Previous)
    end,
    ok.

setup() ->
    Previous = saved_fixture_env(),
    try
        ok = setup_owned(),
        Previous
    catch
        Class:Reason:Stack ->
            restore_fixture_env(Previous),
            erlang:raise(Class, Reason, Stack)
    end.

setup_owned() ->
    application:set_env(imboy, jwt_key, <<"0123456789abcdef0123456789abcdef">>),
    meck:new(talk_record_content_common, [passthrough, no_link]),
    meck:expect(talk_record_content_common, visible_or_404, fun
        (7, 8) ->
            {ok, #{<<"acl_revision">> => 1, <<"media_status">> => <<"assembling">>}};
        (_, _) ->
            {error, not_found}
    end),
    meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(elib_pg, with_conn, fun(F) -> F(fake_conn) end),
    meck:expect(elib_pg, query, fun(_, _) -> {ok, [winner_row()]} end),
    meck:expect(elib_pg, query, fun(_, _, _) -> {ok, [winner_row()]} end),
    meck:new(attachment_repo, [passthrough, no_link]),
    meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) -> ok end),
    meck:new(attachment_storage, [passthrough, no_link]),
    meck:expect(attachment_storage, frozen_location, fun(_, _) ->
        {ok, #{
            driver => garage,
            container => <<"imboy">>,
            key => <<"part-key">>,
            garage_config => #{}
        }}
    end),
    meck:new(attachment_client_presign, [passthrough, no_link]),
    meck:expect(attachment_client_presign, presign_frozen, fun(_Loc, Ttl) ->
        ?assert(Ttl =< 120),
        {ok, <<"https://s3.example.invalid/b/part?sig=z">>, erlang:system_time(second) + Ttl}
    end),
    meck:new(talk_record_assembly_logic, [passthrough, no_link]),
    Parts = [
        #{
            <<"id">> => 11,
            <<"seq">> => 0,
            <<"attachment_id">> => 22,
            <<"sha256">> => binary:encode_hex(crypto:hash(sha256, <<"audio">>), lowercase),
            <<"byte_size">> => 5,
            <<"start_ms">> => 0,
            <<"end_ms">> => 1000
        }
    ],
    Manifest = talk_record_assembly_logic:build_manifest(1, Parts),
    application:set_env(imboy, parts_test_manifest_hash, maps:get(<<"manifest_hash">>, Manifest)),
    meck:expect(talk_record_assembly_logic, find_tx, fun(_, _) ->
        {ok, #{
            <<"capture_id">> => 1,
            <<"manifest_hash">> => maps:get(<<"manifest_hash">>, Manifest),
            <<"segments">> => maps:get(<<"parts">>, Manifest)
        }}
    end),
    meck:expect(talk_record_assembly_logic, confirmed_parts_tx, fun(_, _) -> {ok, Parts} end),
    meck:new(talk_record_ds, [passthrough, no_link]),
    meck:expect(talk_record_ds, capabilities, fun() -> #{<<"max_part_bytes">> => 1024} end),
    meck:new(attachment_derived_artifact, [passthrough, no_link]),
    meck:expect(attachment_derived_artifact, with_live_spool, fun(22, _, F) ->
        attachment_upload_spool:with_source(<<"audio">>, F)
    end),
    ok.

cleanup(Previous) ->
    try
        meck:unload([
            talk_record_content_common,
            elib_pg,
            talk_record_assembly_logic,
            talk_record_ds,
            attachment_derived_artifact,
            attachment_repo,
            attachment_storage,
            attachment_client_presign
        ])
    after
        restore_fixture_env(Previous)
    end.

saved_fixture_env() ->
    [{Key, application:get_env(imboy, Key)} || Key <- [jwt_key, parts_test_manifest_hash]].

restore_fixture_env(Previous) ->
    lists:foreach(fun
        ({Key, undefined}) -> ok = application:unset_env(imboy, Key);
        ({Key, {ok, Value}}) -> ok = application:set_env(imboy, Key, Value)
    end, Previous).

%% The ordinary and streaming setup callbacks both override these two keys.
%% Check actual callback restoration with absent and explicitly set values,
%% without exposing any pre-existing runtime key in an assertion/log.
fixture_env_restore_test_() ->
    {timeout, 30, fun() ->
        Original = saved_fixture_env(),
        try
            Existing = [{jwt_key, {ok, <<"synthetic-prior-playback-key-32bytes">>}},
                {parts_test_manifest_hash, {ok, <<"synthetic-prior-manifest">>}}],
            Absent = [{jwt_key, undefined}, {parts_test_manifest_hash, undefined}],
            lists:foreach(fun(Previous) ->
                check_fixture_restore(fun setup/0, fun cleanup/1, Previous),
                check_fixture_restore(fun stream_setup/0, fun stream_cleanup/1, Previous)
            end, [Existing, Absent])
        after
            restore_fixture_env(Original)
        end
    end}.

check_fixture_restore(Setup, Cleanup, Previous) ->
    restore_fixture_env(Previous),
    Context = Setup(),
    try
        true = Context =:= Previous,
        true = saved_fixture_env() =/= Previous
    after
        Cleanup(Context)
    end,
    true = saved_fixture_env() =:= Previous,
    ok.

%% 测试内自签分片票据（与 open/2 同 claims；open 响应已不下发 ticket URL）。
test_ticket(Uid, Rid) ->
    Key = <<"0123456789abcdef0123456789abcdef">>,
    Now = os:system_time(second),
    imboy_jwt:sign(
        #{
            <<"aud">> => <<"talk_record_playback_parts">>,
            <<"sub">> => <<"talk_record_playback_parts">>,
            <<"uid">> => Uid,
            <<"rid">> => Rid,
            <<"acl">> => 1,
            <<"manifest">> => element(2, application:get_env(imboy, parts_test_manifest_hash)),
            <<"iat">> => Now,
            <<"exp">> => Now + 120
        },
        Key
    ).
