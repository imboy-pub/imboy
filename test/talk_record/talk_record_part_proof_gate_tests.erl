-module(talk_record_part_proof_gate_tests).
-moduledoc "V3（B01 §7 gate 4 / B09）：legacy 分片 SHA-256 proof receipt 门——fail-closed 契约测试。".
%%%
%% legacy 历史分片（无 direct 账本）必须持可信 SHA-256 proof receipt
%% （attachment_talk_part_proof，独立 worker 字节级核对后落账）才能换
%% presigned GET；无 receipt → part_proof_required（fail-closed，不晋升）。
%% Edge 的逐请求字节 hash 比对职责随其退役移交本门。
%%%

-include_lib("eunit/include/eunit.hrl").

proof_gate_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        ?_test(begin
            %% 场景 1：legacy 分片（无 direct 账本）且无 receipt → fail-closed
            meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) ->
                {error, not_confirmed}
            end),
            put(proof_scenario, no_receipt),
            %% 场景 1：legacy 分片（无 direct 账本）且无 receipt → fail-closed
            %% （V3：open 直签分片 URL 同样 fail-closed，不下发不可播放地址）
            ?assertEqual(
                {error, part_proof_required},
                talk_record_playback_parts:open(7, 8)
            ),
            T0 = test_ticket(),
            R1 = talk_record_playback_parts:edge_target(T0, 0),
            ?assertMatch({error, part_proof_required}, R1),
            %% 场景 2：同 legacy 分片 + 可信 receipt → 晋升
            put(proof_scenario, with_receipt),
            ?assertMatch(
                {ok, {verified_part, <<"signed">>, _, _}},
                talk_record_playback_parts:edge_target(T0, 0)
            ),
            %% 场景 3：direct winner 链（账本有账）→ 正常晋升（receipt 无关）
            meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, _) -> ok end),
            put(proof_scenario, direct_winner),
            ?assertMatch(
                {ok, {verified_part, <<"signed">>, _, _}},
                talk_record_playback_parts:edge_target(T0, 0)
            ),
            ok
        end)
    end}.

%% ===== 内部 =====

test_ticket() ->
    Key = <<"0123456789abcdef0123456789abcdef">>,
    Now = os:system_time(second),
    imboy_jwt:sign(
        #{
            <<"aud">> => <<"talk_record_playback_parts">>,
            <<"sub">> => <<"talk_record_playback_parts">>,
            <<"uid">> => 7,
            <<"rid">> => 8,
            <<"acl">> => 1,
            <<"manifest">> => element(2, application:get_env(imboy, proof_manifest_hash)),
            <<"iat">> => Now,
            <<"exp">> => Now + 120
        },
        Key
    ).

row() ->
    #{
        <<"path">> => <<"part-key">>,
        <<"file_hash256">> => <<"aa">>,
        <<"size">> => 5
    }.

setup() ->
    Prev = application:get_env(imboy, jwt_key),
    application:set_env(imboy, jwt_key, <<"0123456789abcdef0123456789abcdef">>),
    application:set_env(imboy, talk_record_playback_ttl_seconds, 120),
    ok = meck:new(
        [
            elib_pg,
            attachment_repo,
            attachment_storage,
            attachment_storage_garage,
            talk_record_content_common,
            talk_record_ds
        ],
        [passthrough, no_link]
    ),
    meck:expect(elib_pg, with_conn, fun(F) -> F(fake_conn) end),
    %% recheck_part 的 position 绑定查询（query/2 形态）
    meck:expect(elib_pg, query, fun(_Sql, _Args) -> {ok, [{1}]} end),
    meck:expect(talk_record_content_common, visible_or_404, fun
        (7, 8) ->
            {ok, #{<<"acl_revision">> => 1, <<"media_status">> => <<"assembling">>}};
        (_, _) ->
            {error, not_found}
    end),
    Bytes = binary:copy(<<"a">>, 150000),
    Parts = [
        #{
            <<"id">> => 11,
            <<"seq">> => 0,
            <<"attachment_id">> => 22,
            <<"sha256">> => binary:encode_hex(crypto:hash(sha256, Bytes), lowercase),
            <<"byte_size">> => byte_size(Bytes),
            <<"duration_ms">> => 1000,
            <<"start_ms">> => 0,
            <<"end_ms">> => 1000
        }
    ],
    M = talk_record_assembly_logic:build_manifest(1, Parts),
    application:set_env(imboy, proof_manifest_hash, maps:get(<<"manifest_hash">>, M)),
    AssemblyRow = #{
        <<"capture_id">> => 1,
        <<"manifest_hash">> => maps:get(<<"manifest_hash">>, M),
        <<"segments">> => maps:get(<<"parts">>, M)
    },
    meck:expect(talk_record_ds, capabilities, fun() -> #{<<"max_part_bytes">> => 200000} end),
    meck:expect(attachment_storage, frozen_location, fun(_, _) ->
        {ok, #{driver => garage, container => <<"imboy">>, key => <<"part-key">>}}
    end),
    meck:expect(attachment_storage_garage, presign_snapshot, fun(_, _) ->
        {ok, <<"signed">>}
    end),
    %% 场景化 query/3 分发（snapshot_tx 的 find_tx/confirmed_parts_tx +
    %% winner 台账/位置 + proof receipt）。默认=无 receipt。
    Scenario = put(proof_scenario, no_receipt),
    _ = Scenario,
    meck:expect(elib_pg, query, fun(_C, Sql, _Args) ->
        Cond =
            case binary:match(Sql, <<"FROM talk_record_assembly WHERE">>) of
                nomatch ->
                    case binary:match(Sql, <<"FROM talk_record_audio_part">>) of
                        nomatch -> snapshot_fallback(get(proof_scenario), Sql);
                        _ -> {ok, Parts}
                    end;
                _ ->
                    {ok, [AssemblyRow]}
            end,
        Cond
    end),
    Prev.

%% query/3 场景分发（winner 台账/位置 + direct-absence + receipt）。
snapshot_fallback(no_receipt, Sql) ->
    case binary:match(Sql, <<"attachment_talk_part_proof">>) of
        nomatch ->
            case binary:match(Sql, <<"FROM attachment WHERE id">>) of
                nomatch ->
                    %% direct-absence EXISTS → 无账本
                    {ok, [#{<<"direct">> => false}]};
                _ ->
                    {ok, [row()]}
            end;
        _ ->
            %% receipt SELECT → 无 receipt
            {ok, []}
    end;
snapshot_fallback(with_receipt, Sql) ->
    case binary:match(Sql, <<"FROM attachment WHERE id">>) of
        nomatch ->
            case binary:match(Sql, <<"attach_pending">>) of
                nomatch ->
                    %% receipt SELECT → 有 receipt
                    {ok, [{1}]};
                _ ->
                    {ok, [#{<<"direct">> => false}]}
            end;
        _ ->
            {ok, [row()]}
    end;
snapshot_fallback(direct_winner, Sql) ->
    case binary:match(Sql, <<"FROM attachment WHERE id">>) of
        nomatch -> {ok, []};
        _ -> {ok, [row()]}
    end;
snapshot_fallback(_, _) ->
    {ok, []}.

cleanup(Prev) ->
    [
        catch meck:unload(M)
     || M <- [
            elib_pg,
            attachment_repo,
            attachment_storage,
            attachment_storage_garage,
            talk_record_content_common,
            talk_record_assembly_logic,
            talk_record_ds,
            talk_record_client_gate
        ]
    ],
    application:unset_env(imboy, talk_record_playback_ttl_seconds),
    application:unset_env(imboy, proof_manifest_hash),
    case Prev of
        {ok, K} -> application:set_env(imboy, jwt_key, K);
        undefined -> application:unset_env(imboy, jwt_key)
    end,
    ok.
