-module(talk_record_playback_stream_tests).
-include_lib("eunit/include/eunit.hrl").

range_test() ->
    F = fun talk_record_playback_handler:byte_range/2,
    ?assertEqual({ok, 200, 0, 100}, F(undefined, 100)),
    ?assertEqual({ok, 206, 10, 10}, F(<<"bytes=10-19">>, 100)),
    ?assertEqual({ok, 206, 95, 5}, F(<<"bytes=95-999">>, 100)),
    ?assertEqual({ok, 206, 90, 10}, F(<<"bytes=90-">>, 100)),
    ?assertEqual({ok, 206, 95, 5}, F(<<"bytes=-5">>, 100)),
    ?assertEqual({ok, 206, 0, 100}, F(<<"bytes=-999">>, 100)),
    lists:foreach(
        fun(R) -> ?assertEqual({error, range_not_satisfiable}, F(R, 100)) end,
        [
            <<"bytes=100-">>,
            <<"bytes=9-8">>,
            <<"bytes=0-1,4-5">>,
            <<"bytes=-0">>,
            <<"bytes=+1-2">>,
            <<"items=1-2">>,
            <<"bytes=1-2-3">>
        ]
    ).

identity_acl_media_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        ?_test(begin
            Ticket = ticket(),
            ?assertMatch({ok, _}, talk_record_grant_playback:verify_ticket(Ticket, 700001, 800001)),
            Calls = meck:num_calls(talk_record_repo, find_visible, '_'),
            ?assertEqual(
                {error, playback_ticket_invalid},
                talk_record_grant_playback:verify_ticket(Ticket, 700002, 800001)
            ),
            ?assertEqual(
                {error, playback_ticket_invalid},
                talk_record_grant_playback:verify_ticket(Ticket, 700001, 800002)
            ),
            ?assertEqual(Calls, meck:num_calls(talk_record_repo, find_visible, '_')),
            meck:expect(talk_record_repo, find_visible, fun(_, _) -> {error, not_found} end),
            ?assertEqual(
                {error, not_found}, talk_record_grant_playback:verify_ticket(Ticket, 700001, 800001)
            ),
            meck:expect(talk_record_repo, find_visible, fun(_, _) ->
                {ok, row(2, <<"available">>)}
            end),
            ?assertEqual(
                {error, acl_stale}, talk_record_grant_playback:verify_ticket(Ticket, 700001, 800001)
            ),
            meck:expect(talk_record_repo, find_visible, fun(_, _) ->
                {ok, row(1, <<"assembling">>)}
            end),
            ?assertMatch(
                {error, _}, talk_record_grant_playback:verify_ticket(Ticket, 700001, 800001)
            ),
            Expired = imboy_jwt:sign(
                #{
                    <<"aud">> => <<"talk_record_playback">>,
                    <<"sub">> => <<"talk_record_playback">>,
                    <<"rid">> => 800001,
                    <<"uid">> => 700001,
                    <<"acl">> => 1,
                    <<"iat">> => os:system_time(second) - 120,
                    <<"exp">> => os:system_time(second) - 60
                },
                key()
            ),
            ?assertMatch(
                {error, _}, talk_record_grant_playback:verify_ticket(Expired, 700001, 800001)
            )
        end)
    end}.

stream_bytes_and_revocation_test_() ->
    {setup, fun stream_setup/0, fun stream_cleanup/1, fun(_) ->
        ?_test(begin
            put(stream_bytes, []),
            put(revoke_after_chunk, false),
            T = ticket(),
            Base = #{
                method => <<"GET">>,
                bindings => #{id => <<"800001">>},
                qs => <<"ticket=", T/binary>>,
                headers => #{<<"range">> => <<"bytes=2-5">>}
            },
            %% V3 下载直连：GET 直签 presigned GET（200 JSON 信封，不再 302
            %% 边缘/503）——mint 边界 mock（attachment_client_presign），
            %% 播放器直连 S3（credentials omit；Range resume 按 contract）。
            %% mint 边界 mock（handler 合同级：直签信封由 logic 产出）。
            meck:new(talk_record_playback_stream, [passthrough, no_link, unstick]),
            meck:expect(talk_record_playback_stream, mint_published_audio, fun(_Rid, _Aid) ->
                {ok, <<"https://s3.example.invalid/b/k?X-Amz-Signature=x">>,
                    erlang:system_time(second) + 120}
            end),
            {ok, RespMint, _} = talk_record_playback_handler:init(Base, #{
                current_uid => 700001
            }),
            Payload = elib_response_test_payload(RespMint),
            ?assertEqual(
                <<"https://s3.example.invalid/b/k?X-Amz-Signature=x">>,
                maps:get(<<"url">>, Payload)
            ),
            ?assert(is_integer(maps:get(<<"expires_at">>, Payload))),
            ?assertEqual(<<"GET">>, maps:get(<<"method">>, Payload)),
            Reads = meck:num_calls(attachment_artifact_reader, with_range, '_'),
            put(stream_bytes, []),
            {ok, Head, _} = talk_record_playback_handler:init(Base#{method => <<"HEAD">>}, #{
                current_uid => 700001
            }),
            ?assertEqual(206, maps:get(status, Head)),
            ?assertEqual([], get(stream_bytes)),
            ?assertEqual(Reads, meck:num_calls(attachment_artifact_reader, with_range, '_')),
            %% 记录不可见（撤权/删除语义）：HEAD recheck → 404。
            meck:expect(talk_record_repo, find_visible, fun(_, _) ->
                {error, not_found}
            end),
            {ok, Revoked, _} = talk_record_playback_handler:init(
                Base#{method => <<"HEAD">>}, #{current_uid => 700001}
            ),
            ?assertEqual(404, maps:get(status, Revoked)),
            meck:expect(talk_record_repo, find_visible, fun(_, _) ->
                {ok, row(1, <<"available">>)}
            end),
            {ok, Denied, _} = talk_record_playback_handler:init(Base, #{current_uid => 700002}),
            ?assertEqual(403, maps:get(status, Denied))
        end)
    end}.

edge_source_gate_test_() ->
    {setup, fun stream_setup/0, fun stream_cleanup/1, fun(_) ->
        ?_test(begin
            %% closeout：attachment_edge_redirect 已在 stream_setup 里
            %% meck（passthrough），此处只重设期望即可，重复 meck:new 会
            %% already_started 崩溃；卸载统一留给 stream_cleanup
            Mods = [
                attachment_repo,
                attachment_storage,
                attachment_storage_garage,
                attachment_client_presign,
                attachment_derived_artifact
            ],
            [meck:new(M, [passthrough, no_link]) || M <- Mods],
            try
                meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) -> ok end),
                meck:expect(attachment_storage, frozen_location, fun(_, _) ->
                    {ok, #{driver => garage}}
                end),
                meck:expect(attachment_storage_garage, presign_snapshot, fun(_, _) ->
                    {ok, <<"direct-url">>}
                end),
                ?assertEqual(
                    {ok, <<"direct-url">>}, talk_record_playback_stream:edge_target(ticket())
                ),
                meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) ->
                    {error, not_confirmed}
                end),
                meck:expect(elib_pg, query, fun(_, Sql, _) ->
                    case binary:match(Sql, <<"SELECT EXISTS">>) of
                        nomatch -> {ok, [published_row()]};
                        _ -> {ok, [#{<<"direct">> => false}]}
                    end
                end),
                %% V3（F5）：legacy 兜底腿切客户端 endpoint 直签——不再经
                %% attachment_edge_redirect 签内部 URL。
                meck:expect(attachment_derived_artifact, metadata, fun(_Aid) ->
                    {ok, #{<<"path">> => <<"legacy-key">>}}
                end),
                meck:expect(attachment_storage, frozen_location, fun(<<"legacy-key">>, _) ->
                    {ok, #{
                        driver => garage,
                        container => <<"imboy">>,
                        key => <<"legacy-key">>,
                        garage_config => #{}
                    }}
                end),
                meck:expect(attachment_client_presign, presign_derived, fun(_Aid, Ttl) ->
                    ?assert(Ttl =< 120),
                    {ok, <<"legacy-signed-url">>, erlang:system_time(second) + Ttl}
                end),
                ?assertEqual(
                    {ok, <<"legacy-signed-url">>},
                    talk_record_playback_stream:edge_target(ticket())
                ),
                meck:expect(elib_pg, query, fun(_, Sql, _) ->
                    case binary:match(Sql, <<"SELECT EXISTS">>) of
                        nomatch -> {ok, [published_row()]};
                        _ -> {ok, [#{<<"direct">> => true}]}
                    end
                end),
                ?assertEqual(
                    {error, not_confirmed}, talk_record_playback_stream:edge_target(ticket())
                ),
                meck:expect(elib_pg, query, fun(_, Sql, _) ->
                    case binary:match(Sql, <<"SELECT EXISTS">>) of
                        nomatch -> {ok, [published_row()]};
                        _ -> {error, db_unavailable}
                    end
                end),
                ?assertEqual(
                    {error, db_unavailable}, talk_record_playback_stream:edge_target(ticket())
                ),
                meck:expect(talk_record_repo, find_visible, fun(_, _) -> {error, not_found} end),
                ?assertMatch({error, _}, talk_record_playback_stream:edge_target(ticket())),
                ?assertEqual(1, meck:num_calls(attachment_storage_garage, presign_snapshot, '_'))
            after
                [catch meck:unload(M) || M <- Mods]
            end
        end)
    end}.

%% elib_response 经 meck 的 cowboy_req:reply/4 落到 Req map（test_status/
%% test_body 形状由 stream_setup 的 reply expect 决定）。
elib_response_test_payload(Resp) ->
    Envelope = jsone:decode(maps:get(response_body, Resp)),
    maps:get(<<"payload">>, Envelope).

stream_setup() ->
    Prev = setup(),
    put(stream_bytes, []),
    put(revoke_after_chunk, false),
    ok = meck:new(elib_pg, [passthrough, no_link]),
    meck:expect(elib_pg, with_conn, fun(F) -> F(test_connection) end),
    %% T5 读取权威：assembly 已发布成品行（published_audio_tx 查询）；
    %% edge_target 现行链路先核 direct winner 台账（verify_direct_winner_tx
    %% 的 AS verified / direct_absence_tx 的 AS direct 两条 SELECT EXISTS），
    %% 按 SQL 形态分发：verified=false → direct=false → 判定 legacy_derived，
    %% 才会回落 attachment_edge_redirect 预签（本用例的期望路径）
    meck:expect(elib_pg, query, fun(_C, Sql, _Args) ->
        case
            {
                binary:match(Sql, <<" AS verified">>),
                binary:match(Sql, <<" AS direct">>)
            }
        of
            {nomatch, nomatch} -> {ok, [published_row()]};
            {_, nomatch} -> {ok, [#{<<"verified">> => false}]};
            _ -> {ok, [#{<<"direct">> => false}]}
        end
    end),
    ok = meck:new(attachment_artifact_reader, [non_strict, no_link]),
    meck:expect(attachment_artifact_reader, with_range, fun(_Row, Offset, Length, F) ->
        attachment_upload_spool:with_source(
            binary:part(binary:copy(<<"synthetic-audio">>, 10000), Offset, Length), F
        )
    end),
    ok = meck:new(cowboy_req, [passthrough, unstick, no_link]),
    meck:expect(cowboy_req, reply, fun(Status, H, B, Req) ->
        Req#{status => Status, response_headers => H, response_body => B}
    end),
    meck:expect(cowboy_req, stream_reply, fun(Status, H, Req) ->
        Req#{status => Status, response_headers => H}
    end),
    meck:expect(cowboy_req, stream_body, fun(B, _Fin, _Req) ->
        put(stream_bytes, [B | get(stream_bytes)]),
        case get(revoke_after_chunk) of
            true ->
                meck:expect(
                    talk_record_repo,
                    find_visible,
                    fun(_, _) -> {error, not_found} end
                );
            _ ->
                ok
        end,
        ok
    end),
    Prev.
stream_cleanup(Prev) ->
    application:unset_env(imboy, edge_base_url),
    application:unset_env(imboy, base_url),
    %% 防御式卸载（前置用例失败跳过部分 mock 安装时不得级联崩溃）
    [
        catch meck:unload(M)
     || M <- [
            cowboy_req,
            attachment_artifact_reader,
            elib_pg,
            attachment_edge_redirect,
            talk_record_playback_stream,
            attachment_client_presign
        ]
    ],
    erase(stream_bytes),
    erase(revoke_after_chunk),
    catch cleanup(Prev).

setup() ->
    Prev = application:get_env(imboy, jwt_key),
    application:set_env(imboy, jwt_key, key()),
    ok = meck:new(talk_record_repo, [passthrough, no_link]),
    meck:expect(talk_record_repo, find_visible, fun(_, _) -> {ok, row(1, <<"available">>)} end),
    Prev.
cleanup(Prev) ->
    catch meck:unload(talk_record_repo),
    case Prev of
        {ok, V} -> application:set_env(imboy, jwt_key, V);
        undefined -> application:unset_env(imboy, jwt_key)
    end.
row(Acl, Media) -> #{<<"acl_revision">> => Acl, <<"media_status">> => Media}.

%% T5 读取权威：published_audio_tx 查询返回的已发布成品附件行。
published_row() ->
    #{
        <<"id">> => 900001,
        <<"size">> => 150000,
        <<"path">> => <<"talk-record/final/synthetic.aac">>,
        <<"file_hash256">> => binary:copy(<<"a">>, 64)
    }.
key() -> <<"synthetic-playback-signing-key-000000000001">>.
ticket() ->
    imboy_jwt:sign(
        #{
            <<"aud">> => <<"talk_record_playback">>,
            <<"sub">> => <<"talk_record_playback">>,
            <<"rid">> => 800001,
            <<"uid">> => 700001,
            <<"acl">> => 1,
            <<"iat">> => os:system_time(second),
            <<"exp">> => os:system_time(second) + 60
        },
        key()
    ).
