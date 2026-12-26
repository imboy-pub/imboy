%%% W403 的 widget Direct V1 辅助：与 attachment_lifecycle_v5_w601_w2_upload_tests
%%% 的同名 /3 辅助同链路（真实签名 staging PUT → proof_pending → 受限 proof
%%% worker → attempt confirm → WINNER 回读），区别只在「字节由调用方声明」——
%%% W601 套件固定 ?BODY，W403 见证需要换体（roundtrip 自带字节、sealed 文本
%%% 及其干净对照）。独立成模块而不并入 W601 套件：该文件已逼近测试文件行数
%%% 棘轮（scripts/checks/file_size_ratchet.py，test 上限 2000 行）。
-module(attachment_lifecycle_v5_w403_widget_direct_helpers).

-export([
    with_widget_registration/4,
    widget_sealed_body_case/2,
    put_and_confirm_widget/4,
    assert_widget_direct_confirmation/4
]).

-include_lib("eunit/include/eunit.hrl").

-define(W2, attachment_lifecycle_v5_w601_w2_upload_tests).
-define(F, attachment_w403_http_fixture).

%% 与 W601 的 with_widget_registration/3 同一注册作用域（registry 根切换并在
%% after 还原），presign 的 size_bytes / object_hash 取调用方声明的字节。
with_widget_registration(S, Driver, Bytes, Fun) ->
    Registry = attachment_storage:registry(),
    {Root, Roots} = maps:take(<<"w403-garage-root">>, maps:get(roots, Registry)),
    ok = application:set_env(
        imboy, attachment_storage_registry, Registry#{roots => Roots#{<<"w403-garage">> => Root}}
    ),
    try
        Cid = elib_uuid:gen_v7(),
        Fixture = #{fixture => S, client_upload_id => Cid},
        Registered = widget_register(Fixture, Driver, Cid, Bytes),
        ?assert(?F:success(Registered)),
        #{<<"object_key">> := Key, <<"upload">> := #{<<"method">> := <<"PUT">>}} =
            Grant = ?F:payload(Registered),
        Fun(Fixture, Cid, Key, Grant)
    after
        application:set_env(imboy, attachment_storage_registry, Registry)
    end.

%% 与 W601 raw_register/5 的 cs_widget 分支同形。换体注册另发一次不带访客
%% token 的同形 presign 并断言 401——sealed 证据串首位的 401 由此取得；
%% 真实 presign 随后以同一 client_upload_id 发出。
widget_register(T, Driver, Cid, Bytes) ->
    S = maps:get(fixture, T),
    ?W2:set_registry_ns(Driver),
    Path = ?F:widget_path(S, <<"presign">>),
    Body = #{
        mime => <<"text/plain">>,
        size_bytes => byte_size(Bytes),
        object_hash => eb_asset_content:sha256_hex(Bytes),
        file_name => <<"w403.txt">>,
        client_upload_id => Cid,
        installation_id => maps:get(installation_id, S)
    },
    Headers = maps:get(widget_headers, S),
    Denied = ?F:request(
        S,
        post,
        Path,
        Body,
        maps:remove(<<"x-cs-visit-token">>, Headers),
        <<"application/json">>
    ),
    ?assertEqual(401, maps:get(status, Denied)),
    ?F:request(S, post, Path, Body, Headers, <<"application/json">>).

%% Real Widget Direct V1 witness for the W403 sealed-text case.
%% Both controls traverse the same restricted worker queue and frozen store.
widget_sealed_body_case(S, Bytes) ->
    <<Prefix:65537/binary, 1, Tail/binary>> = Bytes,
    Clean = <<Prefix/binary, $a, Tail/binary>>,
    with_widget_registration(S, garage, Clean, fun(_, _, Key, Grant) ->
        {Asset, Attempt, Job} = sealed_stage_and_queue(S, Key, Grant, Clean),
        ?assertEqual(<<"0">>, wait_sealed_proof(Job ++ ".exit", 80)),
        ?assert(?F:success(?W2:widget_confirm(S, Key, Attempt))),
        {ok, [#{<<"status">> := <<"active">>}]} = elib_pg:query(
            <<"SELECT status::text AS status FROM enterprise_asset WHERE id=$1">>, [Asset]
        )
    end),
    with_widget_registration(S, garage, Bytes, fun(_, _, Key, Grant) ->
        {Asset, Attempt, Job} = sealed_stage_and_queue(S, Key, Grant, Bytes),
        assert_sealed_text_rejected(Key, Grant, Bytes),
        ?assertEqual(<<"1">>, wait_sealed_proof(Job ++ ".exit", 80)),
        {ok, Log} = file:read_file(Job ++ ".log"),
        ?assertNotEqual(nomatch, binary:match(Log, <<"PROOF_FAILED stage=scan">>)),
        Rejected = ?W2:widget_confirm(S, Key, Attempt),
        ?assertEqual(409, maps:get(status, Rejected)),
        ?assertNot(?F:success(Rejected)),
        {ok, [#{<<"published">> := 0}]} = elib_pg:query(
            <<
                "SELECT count(*)::int AS published FROM enterprise_asset_direct_link l "
                "JOIN enterprise_asset a ON a.id=l.asset_id WHERE l.object_key=$1 "
                "AND (a.status::text='active' OR l.binding_state='bound')"
            >>,
            [Key]
        ),
        Base = ?F:widget_path(S, <<"content">>),
        [PrefixPath, _] = binary:split(Base, <<"/content">>),
        AssetB = integer_to_binary(Asset),
        InstallB = integer_to_binary(maps:get(installation_id, S)),
        Read = ?F:request(
            S,
            get,
            <<PrefixPath/binary, "/", AssetB/binary, "/content?installation_id=", InstallB/binary>>,
            <<>>,
            maps:get(widget_headers, S),
            <<"application/json">>
        ),
        ?assert(lists:member(maps:get(status, Read), [403, 404]))
    end).

sealed_stage_and_queue(S, Key, #{<<"attempt_id">> := Attempt} = Grant, Bytes) ->
    {Url, Headers, Bucket, Staging} = ?W2:garage_put_grant(Grant),
    ?assertEqual(200, ?W2:garage_put_status(Url, Headers, Bytes)),
    ?assertEqual({ok, Bytes}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Staging)),
    Pending = ?W2:widget_confirm(S, Key, Attempt),
    ?assertEqual(409, maps:get(status, Pending)),
    {ok, #{<<"msg">> := <<"proof_pending">>}} = ?W2:json_body(maps:get(body, Pending)),
    {ok, [#{<<"asset_id">> := Asset}]} = elib_pg:query(
        <<"SELECT asset_id FROM enterprise_asset_direct_link WHERE object_key=$1 AND binding_state='reserved'">>,
        [Key]
    ),
    Queue = os:getenv("W601_PROOF_QUEUE"),
    true = is_list(Queue) andalso Queue =/= "",
    Job = filename:join(Queue, integer_to_list(Asset)),
    ok = file:write_file(Job ++ ".tmp", <<>>, [exclusive]),
    ok = file:rename(Job ++ ".tmp", Job ++ ".request"),
    {Asset, Attempt, Job}.

assert_sealed_text_rejected(Key, Grant, Bytes) ->
    {_Url, _Headers, Bucket, _Staging} = ?W2:garage_put_grant(Grant),
    {ok, [#{<<"target_key">> := Target}]} = elib_pg:query(
        <<"SELECT target_key FROM attach_direct_attempt WHERE object_key=$1">>, [Key]
    ),
    {ok, Bytes} = attachment_storage_garage:read(<<"w403-garage">>, Bucket, Target),
    Total = byte_size(Bytes),
    Read = fun(Offset, Count) ->
        case Offset < Total of
            true -> {ok, binary:part(Bytes, Offset, min(Count, Total - Offset))};
            false -> eof
        end
    end,
    ?assertEqual(
        {error, {mime_content_mismatch, <<"text">>}},
        attachment_content_worker:scan_stream(
            Read,
            fun eb_asset_content:sniff/2,
            <<"text/plain">>,
            erlang:monotonic_time(millisecond) + 30000
        )
    ).

wait_sealed_proof(_, 0) ->
    error(widget_sealed_proof_timeout);
wait_sealed_proof(Exit, Retries) ->
    case file:read_file(Exit) of
        {ok, <<"0\n">>} ->
            <<"0">>;
        {ok, <<"1\n">>} ->
            <<"1">>;
        {error, enoent} ->
            timer:sleep(100),
            wait_sealed_proof(Exit, Retries - 1);
        _ ->
            error(widget_sealed_proof_invalid_exit)
    end.

%% Bytes-parameterized mirror of put_and_confirm_widget/3 for cross-suite
%% callers whose declared body differs from the W601 suite's ?BODY.
put_and_confirm_widget(S, Key, Grant, Bytes) ->
    {Url, Headers, _Bucket, _Staging} = ?W2:garage_put_grant(Grant),
    ?assertEqual(200, ?W2:garage_put_status(Url, Headers, Bytes)),
    assert_widget_direct_confirmation(S, Key, Grant, Bytes).

%% Bytes-parameterized mirror of assert_widget_direct_confirmation/3: same
%% proof_pending -> restricted worker -> confirm -> WINNER read-back chain,
%% asserting the caller-declared body instead of the W601 suite's ?BODY.
assert_widget_direct_confirmation(S, Key, #{<<"attempt_id">> := Attempt} = Grant, Bytes) ->
    {_Url, _Headers, Bucket, _Staging} = ?W2:garage_put_grant(Grant),
    Pending = ?W2:widget_confirm(S, Key, Attempt),
    ?assertEqual(409, maps:get(status, Pending)),
    {ok, #{<<"msg">> := <<"proof_pending">>}} = ?W2:json_body(maps:get(body, Pending)),
    {ok, [#{<<"asset_id">> := Asset}]} = elib_pg:query(
        <<"SELECT asset_id FROM enterprise_asset_direct_link WHERE object_key=$1 AND binding_state='reserved'">>,
        [Key]
    ),
    Queue =
        case os:getenv("W601_PROOF_QUEUE") of
            false -> error(w601_proof_worker_not_configured);
            Directory -> Directory
        end,
    Job = filename:join(Queue, integer_to_list(Asset)),
    ok = file:write_file(Job ++ ".tmp", <<>>),
    ok = file:rename(Job ++ ".tmp", Job ++ ".request"),
    ok = ?W2:await_widget_proof(Job ++ ".exit", 80),
    ?assert(?F:success(?W2:widget_confirm(S, Key, Attempt))),
    {ok, [#{<<"target_key">> := Target, <<"status">> := <<"active">>}]} = elib_pg:query(
        <<
            "SELECT a.target_key, e.status::text AS status FROM attach_direct_attempt a "
            "JOIN enterprise_asset e ON e.id=$2 WHERE a.object_key=$1 AND a.attempt_state='WINNER'"
        >>,
        [Key, Asset]
    ),
    ?assertEqual({ok, Bytes}, attachment_storage_garage:read(<<"w403-garage">>, Bucket, Target)).
