-module(group_member_journal_admission_e2e_tests).
-moduledoc """
F-1 端到端（真节点）：建群 → cutover（真 Ra Journal 权威）→ 经现有产品入口
（cowboy /api/v1/group_member/join，真 JWT 中间件）加入新成员 → 投影行落 PG
→ 新成员经真实 WAL 通道发送群文本（真 session lease proof）。
显式提供 GMA_PG_SYSTEM_ID 与独占 INTTEST_PG_*；缺 GMA_PG_SYSTEM_ID 时只跑
无连接配置断言。目标在创建 marker 库之前校验；peer 不继承旧车道配置。

""".

-include_lib("eunit/include/eunit.hrl").

%% peer:call 远程入口必须显式导出（仓库先例 imboy_real_lifecycle_tests 同合同）。
-export([e2e_main/2]).

-define(TENANT, <<"a3n-e2e">>).
%% 群主 / 邀请人
-define(U1, 88210001).
%% 新成员
-define(U2, 88210002).

admission_e2e_test_() ->
    case os:getenv("GMA_PG_SYSTEM_ID") of
        false -> [];
        "" -> [];
        SystemId -> {timeout, 900, fun() -> run_e2e(list_to_binary(SystemId)) end}
    end.

run_e2e(SystemId) ->
    Target = explicit_target(SystemId),
    ok = verify_database_identity(Target, SystemId),
    run_marker_peer(Target, SystemId).

explicit_target(SystemId) ->
    Host = os:getenv("INTTEST_PG_HOST", "127.0.0.1"),
    PortText = required_env("INTTEST_PG_PORT"),
    Port = list_to_integer(PortText),
    ok = verify_test_target(Host, Port, SystemId),
    #{
        host => Host,
        port => Port,
        username => required_env("INTTEST_PG_USER"),
        password => required_env("INTTEST_PG_PASSWORD"),
        database => <<"postgres">>,
        timeout => 10000
    }.

required_env(Key) ->
    case os:getenv(Key) of
        Value when is_list(Value), Value =/= [] -> Value;
        _ -> error({gma_missing_environment, Key})
    end.

verify_test_target("127.0.0.1", Port, Id) when is_integer(Port), Port > 1024, Port =< 65535 ->
    case test_pg_guard:shared_pg_port(Port) orelse Port =:= 5432 of
        true -> error(gma_shared_pg_port);
        false -> ok
    end,
    case re:run(Id, <<"^[0-9]{1,20}$">>, [{capture, none}]) of
        match -> ok;
        nomatch -> error(gma_invalid_pg_system_id)
    end;
verify_test_target(_, _, _) ->
    error(gma_requires_dedicated_loopback_pg).

require_same_server(#{host := Host, port := Port, username := User}, #{
    host := Host, port := Port, username := User, database := <<"inttest_", _/binary>>
}) ->
    ok;
require_same_server(_, _) ->
    error(gma_marker_target_mismatch).

verify_database_identity(#{database := Name} = Opts, SystemId) ->
    {ok, Conn} = inttest_marker_db:safe_connect(Opts),
    try
        case
            epgsql:squery(
                Conn,
                <<
                    "SELECT system_identifier::text, current_database()::text, "
                    "current_setting('server_version_num') FROM pg_control_system()"
                >>
            )
        of
            {ok, _, [{SystemId, Name, Version}]} when is_binary(Version) ->
                case binary_to_integer(Version) div 10000 of
                    18 -> ok;
                    _ -> error(gma_requires_pg18)
                end;
            _ ->
                error(gma_pg_cluster_or_database_mismatch)
        end
    after
        epgsql:close(Conn)
    end.

run_marker_peer(Runtime, SystemId) ->
    Root = test_root(),
    JournalDir = filename:join(Root, "journal"),
    try
        ok = file:make_dir(JournalDir),
        {ok, Peer} = start_peer(Root),
        try
            Facts = peer:call(Peer, ?MODULE, e2e_main, [{Runtime, SystemId}, JournalDir], 700000),
            case Facts of
                {e2e_failed, C, R, Stack} ->
                    io:format(user, "[e2e-fail] ~p:~p~nstack=~p~n", [C, R, Stack]),
                    error({e2e_failed, C, R});
                _ ->
                    assert_facts(Facts)
            end
        after
            stop_owned_peer(Peer)
        end
    after
        case file:delete(filename:join(Root, "imboy")) of
            ok -> ok;
            {error, enoent} -> ok
        end,
        ok = file:del_dir_r(Root)
    end.

stop_owned_peer(Peer) ->
    try
        peer:stop(Peer)
    catch
        exit:{noproc, _} -> ok
    end.

test_root() ->
    Id = integer_to_list(erlang:system_time(microsecond)) ++ "-" ++ os:getpid(),
    Root = filename:join(os:getenv("TMPDIR", "/tmp"), "gma-e2e-" ++ Id),
    ok = file:make_dir(Root),
    ok = file:change_mode(Root, 8#700),
    Root.

fixture_target_validation_test() ->
    ?assertEqual(ok, verify_test_target("127.0.0.1", 25871, <<"7720132797098655787">>)),
    ?assertError(gma_shared_pg_port, verify_test_target("127.0.0.1", 4323, <<"1">>)),
    ?assertError(gma_shared_pg_port, verify_test_target("127.0.0.1", 15432, <<"1">>)),
    ?assertError(gma_shared_pg_port, verify_test_target("127.0.0.1", 5432, <<"1">>)),
    ?assertError(gma_invalid_pg_system_id, verify_test_target("127.0.0.1", 25871, <<"bad">>)),
    ?assertError(gma_requires_dedicated_loopback_pg, verify_test_target("db", 25871, <<"1">>)),
    Base = #{host => "127.0.0.1", port => 25871, username => "fixture"},
    ?assertEqual(ok, require_same_server(Base, Base#{database => <<"inttest_fresh">>})),
    ?assertError(
        gma_marker_target_mismatch,
        require_same_server(Base, Base#{database => <<"imboy_v1">>})
    ),
    ?assertError(
        gma_marker_target_mismatch,
        require_same_server(Base, Base#{port => 25872, database => <<"inttest_fresh">>})
    ).

assert_facts(Facts) ->
    #{
        http_join_status := 200,
        joined_uid := ?U2,
        join_mode := <<"journal_admission">>,
        pg_member_count := 2,
        intents_left := 0,
        journal_status := {ok, {ok, active, 1}, _},
        wal_msg_seq := Seq,
        wal_recipients := Recipients
    } = Facts,
    true = is_integer(Seq) andalso Seq > 0,
    true = lists:member(?U1, Recipients) andalso lists:member(?U2, Recipients),
    ok.

%%--------------------------------------------------------------------
%% peer 引导（复刻 imboy_real_lifecycle_tests：priv_dir alias 软链）
%%--------------------------------------------------------------------
start_peer(Root) ->
    Paths = [filename:absname(P) || P <- code:get_path()],
    BuildRoot = filename:dirname(filename:dirname(code:which(imboy_app))),
    LinkPath = filename:join(Root, "imboy"),
    ok = file:make_symlink(BuildRoot, LinkPath),
    AliasEbin = filename:join(LinkPath, "ebin"),
    PaArgs = lists:append([["-pa", P] || P <- [AliasEbin | Paths]]),
    {ok, Peer, _Node} = peer:start_link(#{
        connection => standard_io,
        args => ["-no_dot_erlang", "+S", "2:2" | PaArgs],
        env => [{"IMBOYENV", "test"}, {"ERL_AFLAGS", ""}, {"ERL_FLAGS", ""}, {"ERL_ZFLAGS", ""}],
        wait_boot => 15000
    }),
    {ok, Peer}.

%%--------------------------------------------------------------------
%% 在 peer VM 内执行（真 app、真迁移、真 Journal Ra、真 cowboy）
%%--------------------------------------------------------------------
e2e_main({Target, SystemId}, JournalDir) ->
    try
        ok = sanitize_peer_overrides(),
        ok = verify_database_identity(Target, SystemId),
        %% inttest_marker_db needs an application fallback. Declare it only
        %% inside the dedicated peer and use the already checked target.
        ok = application:load(imboy),
        ok = application:set_env(imboy, pg_conf, fixture_pool(Target)),
        Marker = inttest_marker_db:provision(#{
            env_prefix => <<"INTTEST">>, candidate_template => true
        }),
        try
            #{db := Db, server := Server} = Marker,
            Runtime = (inttest_marker_db:connect_opts(Server, Db))#{
                codecs => [{epgsql_codec_rfc3339_bin, []}]
            },
            ok = require_same_server(Target, Runtime),
            ok = verify_database_identity(Runtime, SystemId),
            e2e_main_impl(Runtime, SystemId, JournalDir)
        after
            ok = stop_fixture_app(),
            inttest_marker_db:release(Marker)
        end
    catch
        Class:Reason:Stack ->
            {e2e_failed, Class, Reason, lists:sublist(Stack, 8)}
    end.

stop_fixture_app() ->
    ok = stop_owned_app(imboy),
    %% pgsql lives under pooler_sup rather than the imboy supervision tree.
    stop_owned_app(pooler).

stop_owned_app(App) ->
    case application:stop(App) of
        ok -> ok;
        {error, {not_started, App}} -> ok;
        Error -> error({gma_cannot_stop_fixture_before_release, Error})
    end.

e2e_main_impl(ConnOpts, SystemId, JournalDir) ->
    ok = logger:set_primary_config(level, warning),
    io:format(user, "[e2e] configure~n", []),
    ok = load_and_configure(ConnOpts, JournalDir),
    io:format(user, "[e2e] ensure_all_started(imboy)~n", []),
    {ok, _Apps} = application:ensure_all_started(imboy),
    ok = await_ready(erlang:monotonic_time(millisecond) + 120000),
    ok = verify_running_pool(ConnOpts, SystemId),
    {ok, _} = application:ensure_all_started(inets),

    %% --- 建群（真 create 入口）---
    ok = ensure_user(?U1, <<"gma-e2e-owner">>),
    ok = ensure_user(?U2, <<"gma-e2e-joiner">>),
    {ok, Gid} = group_create_logic:add(0, ?U1, 1, []),
    io:format(user, "[e2e] group=~p created~n", [Gid]),

    %% --- cutover：operator prepare + activate（真 Ra baseline）---
    {ok, #{<<"cutover_epoch">> := Epoch}} = msg_journal_c2g_cutover_repo:prepare(Gid),
    io:format(user, "[e2e] prepared epoch=~p~n", [Epoch]),
    {ok, _Mapping} = msg_journal_c2g_cutover_logic:activate(Gid, Epoch, 15000),
    io:format(user, "[e2e] activated~n", []),

    %% --- 前置：新成员权威 absent、无 PG 行 ---
    Tenant = ?TENANT,
    {ok, {ok, absent}, _} = imboy_journal:group_member_status(Gid, Tenant, Epoch, ?U2, 15000),
    {ok, []} = member_rows(Gid, ?U2),
    io:format(user, "[e2e] precheck absent ok~n", []),

    %% --- 经现有产品入口 join（真 cowboy + 真 JWT 中间件 + fence/admission 全链）---
    Headers = group_join_headers(),
    Body = jsone:encode(#{<<"gid">> => Gid, <<"member_uids">> => [?U2]}),
    Url =
        "http://127.0.0.1:" ++ integer_to_list(ranch:get_port(imboy_listener)) ++
            "/api/v1/group_member/join",
    {ok, {{_, Status, _}, _Headers, RespBody}} = httpc:request(
        post,
        {Url, Headers, "application/json", binary_to_list(Body)},
        [],
        []
    ),
    {ok, Resp, _} = jsone:try_decode(list_to_binary(RespBody), []),
    case maps:get(<<"code">>, Resp) of
        0 -> ok;
        Code -> error({gma_join_failed, Status, Code, maps:with([<<"msg">>, <<"reason">>], Resp)})
    end,
    Payload = maps:get(<<"payload">>, Resp),
    JoinedUids = [U || #{<<"user_id">> := U} <- maps:get(<<"member_list">>, Payload, [])],
    true = lists:member(?U2, JoinedUids),
    io:format(user, "[e2e] http join status=~p joined=~p~n", [Status, JoinedUids]),

    %% --- PG 投影核验 ---
    {ok, [Row]} = member_rows(Gid, ?U2),
    JoinMode = maps:get(<<"join_mode">>, Row),
    1 = maps:get(<<"status">>, Row),
    {ok, [#{<<"member_count">> := 2}]} = elib_pg:query(
        <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid]
    ),
    {ok, [#{<<"intents">> := 0}]} = elib_pg:query(
        <<"SELECT count(*)::int AS intents FROM public.msg_journal_c2g_member_admission_intent ",
            "WHERE group_id=$1">>,
        [Gid]
    ),

    %% --- Journal 权威核验 ---
    {ok, {ok, active, 1}, _} = imboy_journal:group_member_status(Gid, Tenant, Epoch, ?U2, 15000),
    io:format(user, "[e2e] journal active/1 ok~n", []),

    %% --- 新成员发真消息（真 session lease + 真 WAL append）---
    %% session lease 签发的 PG 事实门要求 user_device 行（native，status=1）。
    ok = ensure_native_device(?U2, <<"gma-e2e-dev">>),
    SenderState = session_state(?U2, <<"gma-e2e-dev">>),
    {ok, Attached} = msg_journal_ws_session:attach(SenderState),
    {ok, Proof} = msg_journal_ws_session:group_text_proof(Attached),
    {ok, {ok, Mapping}, _} = imboy_journal:partition_cutover(
        msg_archive_repo:conv_key(<<"c2g">>, 0, Gid), 15000
    ),
    MsgId = <<"gma-e2e-msg-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    Request = #{
        group_id => Gid,
        from_id => ?U2,
        sender_did => <<"gma-e2e-dev">>,
        msg_id => MsgId,
        text => <<"hello from the admitted member"/utf8>>,
        created_at => elib_dt:millisecond()
    },
    io:format(user, "[e2e] sending wal text~n", []),
    {ok, new, Seq, #{event_id := EventId}} = msg_journal_writer:append_group_text(
        Request, Mapping, Proof, 15000
    ),
    io:format(user, "[e2e] wal append seq=~p~n", [Seq]),
    {ok, {ok, Event}, _} = imboy_journal:get_event(EventId, 15000),
    Recipients = maps:get(recipient_uids, Event),

    Before = #{
        http_join_status => Status,
        joined_uid => lists:min(JoinedUids),
        join_mode => JoinMode,
        pg_member_count => 2,
        intents_left => 0,
        journal_status => imboy_journal:group_member_status(Gid, Tenant, Epoch, ?U2, 15000),
        wal_msg_seq => Seq,
        wal_recipients => Recipients
    },
    ok = assert_facts(Before),
    Leave = "http://127.0.0.1:" ++ integer_to_list(ranch:get_port(imboy_listener)) ++
        "/api/v1/group_member/leave",
    ok = post_members(Leave, Headers, Body),
    ok = await_removal(Gid, Epoch, ?U2, 20),
    After = Request#{msg_id => <<MsgId/binary, "-next">>, created_at => elib_dt:millisecond()},
    ?assertEqual({error, group_member_version_mismatch},
        msg_journal_writer:append_group_text(After, Mapping, Proof, 15000)),
    ok = post_members(Leave, Headers, Body),
    ok = await_removal(Gid, Epoch, ?U2, 0),
    ok = batch_removal(Gid, Epoch, Url, Leave, Headers),
    Before.

batch_removal(Gid, Epoch, Join, Leave, Headers) ->
    Targets = [88210003,88210004],
    lists:foreach(fun(U) -> ok = ensure_user(U, integer_to_binary(U)) end, Targets),
    Batch = jsone:encode(#{<<"gid">> => Gid, <<"member_uids">> => Targets}),
    ok = post_members(Join, Headers, Batch),
    %% A missing second member must leave the valid first member untouched.
    Invalid = jsone:encode(#{<<"gid">> => Gid, <<"member_uids">> => [hd(Targets), 88210005]}),
    timer:sleep(3200),
    {ok, {{_, 503, _}, _, _}} = httpc:request(
        post, {Leave, Headers, "application/json", binary_to_list(Invalid)}, [{timeout, 15000}], []
    ),
    {ok, [#{<<"member_count">> := 3}]} = elib_pg:query(
        <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid]
    ),
    lists:foreach(fun(U) ->
        {ok,{ok,active,1},_} = imboy_journal:group_member_status(Gid,?TENANT,Epoch,U,15000)
    end, Targets),
    ok = post_members(Leave, Headers, Batch),
    lists:foreach(fun(U) -> ok = await_removal(Gid, Epoch, U, 20) end, Targets),
    ok = post_members(Leave, Headers, Batch),
    lists:foreach(fun(U) -> ok = await_removal(Gid, Epoch, U, 0) end, Targets).

post_members(Url, Headers, Body) ->
    %% Join and leave share the same three-second actor rate limit.
    timer:sleep(3200),
    {ok, {{_, 200, _}, _, Data}} = httpc:request(
        post, {Url, Headers, "application/json", binary_to_list(Body)}, [{timeout, 15000}], []
    ),
    #{<<"code">> := 0} = jsone:decode(list_to_binary(Data)),
    ok.

await_removal(Gid, Epoch, Uid, N) ->
    {ok, {ok, revoked, 2}, _} = imboy_journal:group_member_status(Gid, ?TENANT, Epoch, Uid, 15000),
    {ok, [#{<<"active">> := Active, <<"revocations">> := Revocations}]} = elib_pg:query(
        <<"SELECT public.fn_msg_journal_c2g_current_member($1, $2) AS active, "
          "count(*)::int AS revocations FROM public.msg_journal_c2g_member_revocation "
          "WHERE group_id=$1 AND user_id=$2 AND cutover_epoch=$3 AND member_version=2">>,
        [Gid, Uid, Epoch]
    ),
    {ok, [#{<<"member_count">> := Count}]} = elib_pg:query(
        <<"SELECT member_count FROM public.\"group\" WHERE id=$1">>, [Gid]
    ),
    case {Active, Revocations, Count} of
        {false, 1, 1} -> ok;
        _ when N > 0 -> timer:sleep(250), await_removal(Gid, Epoch, Uid, N - 1);
        Other -> error({removal_projection_not_ready, Other})
    end.

group_join_headers() ->
    Did = <<"gma-e2e-owner-device">>,
    Vsn = <<"1.0.0">>,
    Os = <<"macos">>,
    Pkg = <<"pub.imboy.gma.fixture">>,
    Key = binary:encode_hex(crypto:strong_rand_bytes(32)),
    ok = ensure_native_device(?U1, Did),
    _ = app_version_ds:set_sign_key(Os, Vsn, Pkg, Key),
    Sign = elib_hasher:hmac_sha256(
        <<Did/binary, "|", Vsn/binary, "|", Os/binary, "|", Pkg/binary>>, Key
    ),
    Token = token_ds:encrypt_token(?U1, Did),
    [
        {"authorization", "Bearer " ++ binary_to_list(Token)},
        {"did", binary_to_list(Did)},
        {"vsn", binary_to_list(Vsn)},
        {"cos", binary_to_list(Os)},
        {"pkg", binary_to_list(Pkg)},
        {"method", "sha256"},
        {"sign", binary_to_list(Sign)}
    ].

%%--------------------------------------------------------------------
%% app env（复刻 imboy_real_lifecycle_tests load_and_configure + journal 键）
%%--------------------------------------------------------------------
sanitize_peer_overrides() ->
    lists:foreach(
        fun({Key, _}) ->
            case lists:prefix("IMBOY_", Key) orelse Key =:= "HTTP_PORT" of
                true -> true = os:unsetenv(Key);
                false -> ok
            end
        end,
        os:env()
    ),
    ok.

fixture_pool(ConnOpts) ->
    #{name => pgsql, init_count => 2, max_count => 10, start_mfa => {epgsql, connect, [ConnOpts]}}.

load_and_configure(ConnOpts, JournalDir) ->
    ok = application:load(imboy_journal),
    ok = application:load(throttle),
    %% This is the canonical group-join rate from sys.config.example.
    ok = application:set_env(throttle, rates, [{three_second_once, 1, 3000}]),
    PgConf = fixture_pool(ConnOpts),
    %% The marker fixture owns schema provisioning. No migration path from app startup.
    ok = application:set_env(imboy, pg_conf, PgConf),
    ok = application:set_env(imboy, super_account, maps:without([codecs], ConnOpts)),
    ok = application:set_env(imboy, sql_driver, pgsql),
    ok = application:set_env(imboy, env, <<"test">>),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
    ok = application:set_env(imboy, projector_callback, msg_journal_c2c_projector_callback),
    ok = application:set_env(imboy, http_port, 0),
    ok = application:set_env(imboy, http_port_adm, 0),
    ok = application:set_env(imboy, listen_ip, {127, 0, 0, 1}),
    ok = application:set_env(imboy, start_mode, http),
    ok = application:set_env(imboy, auto_migrate, false),
    ok = application:set_env(imboy, drain_timeout_ms, 2000),
    ok = application:set_env(imboy, cluster_nodes, []),
    ok = application:set_env(imboy, dsync_enabled, false),
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, JournalDir),
    ok = application:set_env(imboy_journal, required_consumers, [<<"postgres-projector-v1">>]),
    ok.

verify_running_pool(#{database := Db}, SystemId) ->
    case
        elib_pg:query_ro(
            <<"SELECT system_identifier::text AS id, current_database()::text AS db FROM pg_control_system()">>,
            []
        )
    of
        {ok, [#{<<"id">> := SystemId, <<"db">> := Db}]} -> ok;
        _ -> error(gma_runtime_pool_target_mismatch)
    end.

await_ready(Deadline) ->
    case imboy_app:readiness() of
        ready ->
            ok;
        _ ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    timer:sleep(300),
                    await_ready(Deadline);
                false ->
                    error(e2e_app_not_ready)
            end
    end.

%%--------------------------------------------------------------------
%% fixtures（复刻 imboy_real_lifecycle_tests seed）
%%--------------------------------------------------------------------
ensure_user(Uid, Account) ->
    case user_repo:may_exist(Uid) of
        true ->
            ok;
        _ ->
            UserData = #{
                <<"id">> => Uid,
                <<"account">> => Account,
                <<"nickname">> => Account,
                <<"password">> => elib_password:generate(<<"gma-e2e">>),
                <<"mobile">> => Account,
                <<"email">> => <<>>,
                <<"region">> => <<>>,
                <<"avatar">> => <<>>,
                <<"sign">> => <<>>,
                <<"gender">> => 0,
                <<"status">> => 1,
                <<"created_at">> => elib_dt:now(),
                <<"reg_ip">> => <<"127.0.0.1">>,
                <<"reg_cosv">> => <<"gma_e2e">>,
                <<"level_id">> => 1,
                <<"experience">> => 0,
                <<"ref_user_id">> => 0
            },
            {ok, Uid} = user_repo:save(UserData),
            ok
    end.

ensure_native_device(Uid, Did) ->
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO public.user_device (id,user_id,device_type,device_id,status) ",
            "VALUES ($1,$2,'phone',$3,1) ON CONFLICT (id) DO NOTHING">>,
        [Uid * 10 + 7, Uid, Did]
    ),
    ok.

member_rows(Gid, Uid) ->
    elib_pg:query(
        <<"SELECT id,role,is_join,join_mode,status FROM public.group_member ",
            "WHERE group_id=$1 AND user_id=$2">>,
        [Gid, Uid]
    ).

session_state(Uid, Did) ->
    #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"g">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    }.
