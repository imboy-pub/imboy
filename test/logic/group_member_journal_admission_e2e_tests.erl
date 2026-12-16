-module(group_member_journal_admission_e2e_tests).
-moduledoc """
F-1 端到端（真节点）：建群 → cutover（真 Ra Journal 权威）→ 经现有产品入口
（cowboy /api/v1/group_member/join，真 JWT 中间件）加入新成员 → 投影行落 PG
→ 新成员经真实 WAL 通道发送群文本（真 session lease proof）。
所有断言在车道独占 PG（INTTEST_PG_*，a0n_suite 注入）上执行；裸 make eunit
无该环境时按仓库惯例静默让位（空清单）。
""".

-include_lib("eunit/include/eunit.hrl").

%% peer:call 远程入口必须显式导出（仓库先例 imboy_real_lifecycle_tests 同合同）。
-export([e2e_main/2]).

-define(TENANT, <<"a3n-e2e">>).
%% 群主 / 邀请人
-define(U1, 88210001).
%% 新成员
-define(U2, 88210002).
-define(HTTP_PORT, 26803).

admission_e2e_test_() ->
    case os:getenv("INTTEST_PG_PORT") of
        false -> [];
        "" -> [];
        _ -> {timeout, 900, fun run_e2e/0}
    end.

run_e2e() ->
    Host = os:getenv("INTTEST_PG_HOST", "127.0.0.1"),
    Port = list_to_integer(os:getenv("INTTEST_PG_PORT")),
    User = os:getenv("INTTEST_PG_USER", "imboy_user"),
    Password = os:getenv("INTTEST_PG_PASSWORD", ""),
    %% fresh VM 的 unique_integer 恒定（同值撞遗留库）：掺 os pid 与毫秒钟。
    DbName =
        <<"gma_e2e_", (integer_to_binary(elib_dt:millisecond()))/binary, $_,
            (list_to_binary(os:getpid()))/binary>>,
    AdminOpts = #{
        host => Host,
        port => Port,
        username => User,
        password => Password,
        database => <<"postgres">>,
        ssl => false,
        timeout => 15000
    },
    PeerEnv = [
        {"GMA_PG_HOST", Host},
        {"GMA_PG_PORT", integer_to_list(Port)},
        {"GMA_PG_USER", User},
        {"GMA_PG_PASSWORD", Password},
        {"GMA_PG_DB", binary_to_list(DbName)}
    ],
    {ok, Admin} = epgsql:connect(AdminOpts),
    epgsql:squery(Admin, ["DROP DATABASE IF EXISTS ", binary_to_list(DbName)]),
    {ok, _, []} = epgsql:squery(Admin, ["CREATE DATABASE ", binary_to_list(DbName)]),
    epgsql:close(Admin),
    JournalDir = filename:join(
        "/tmp", "gma-e2e-journal-" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = filelib:ensure_dir(filename:join(JournalDir, "keep")),
    try
        {ok, Peer, AliasRoot} = start_peer(),
        try
            Facts = peer:call(Peer, ?MODULE, e2e_main, [PeerEnv, JournalDir], 700000),
            case Facts of
                {e2e_failed, C, R, Stack} ->
                    io:format(user, "[e2e-fail] ~p:~p~nstack=~p~n", [C, R, Stack]),
                    error({e2e_failed, C, R});
                _ ->
                    assert_facts(Facts)
            end
        after
            catch peer:stop(Peer),
            catch file:delete(filename:join(AliasRoot, "imboy")),
            catch file:del_dir(AliasRoot),
            ok = file:del_dir_r(JournalDir)
        end
    after
        {ok, Admin2} = epgsql:connect(AdminOpts),
        epgsql:squery(Admin2, ["DROP DATABASE ", binary_to_list(DbName), " WITH (FORCE)"]),
        epgsql:close(Admin2)
    end.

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
start_peer() ->
    Paths = [filename:absname(P) || P <- code:get_path()],
    BuildRoot = filename:dirname(filename:dirname(code:which(imboy_app))),
    AliasRoot = filename:join(
        os:getenv("TMPDIR", "/tmp"),
        "gma-e2e-peer-" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = filelib:ensure_dir(filename:join(AliasRoot, "keep")),
    LinkPath = filename:join(AliasRoot, "imboy"),
    case file:make_symlink(BuildRoot, LinkPath) of
        ok ->
            ok;
        {error, eexist} ->
            %% 上一轮异常收尾留下的同名链接：删除重建即本轮语义。
            ok = file:delete(LinkPath),
            ok = file:make_symlink(BuildRoot, LinkPath)
    end,
    AliasEbin = filename:join([AliasRoot, "imboy", "ebin"]),
    PaArgs = lists:append([["-pa", P] || P <- [AliasEbin | Paths]]),
    {ok, Peer, _Node} = peer:start_link(#{
        connection => standard_io,
        %% 与 make run 同机制：加载车道真实 sys.a3n.config（完整键集）。
        args => [
            "-no_dot_erlang",
            "-config",
            os:getenv("GMA_LANE_ROOT", "/private/tmp/pg30v5-a3n/gate/imboy") ++
                "/config/sys.a3n"
            | PaArgs
        ],
        %% 车道 OS env 带 IMBOYENV=a3n（strict fail-fast）；peer 子进程继承
        %% 完整 env 并仅把 IMBOYENV 覆盖为 test 宽松环境（无真实 secret 体系），
        %% 生产语义不受影响。
        env => [{"IMBOYENV", "test"} | parent_os_env_without_imboyenv()],
        wait_boot => 15000
    }),
    {ok, Peer, AliasRoot}.

%%--------------------------------------------------------------------
%% 在 peer VM 内执行（真 app、真迁移、真 Journal Ra、真 cowboy）
%%--------------------------------------------------------------------
e2e_main(PeerEnv, JournalDir) ->
    try
        e2e_main_impl(PeerEnv, JournalDir)
    catch
        Class:Reason:Stack ->
            {e2e_failed, Class, Reason, lists:sublist(Stack, 8)}
    end.

e2e_main_impl(PeerEnv, JournalDir) ->
    io:format(user, "[e2e] boot begin imboyenv=~p~n", [os:getenv("IMBOYENV")]),
    ConnOpts = #{
        host => os:getenv("GMA_PG_HOST", "127.0.0.1"),
        port => list_to_integer(os:getenv("GMA_PG_PORT", "0")),
        username => os:getenv("GMA_PG_USER", "imboy_user"),
        password => os:getenv("GMA_PG_PASSWORD", ""),
        database => list_to_binary(os:getenv("GMA_PG_DB", "")),
        ssl => false,
        timeout => 15000,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    ok = logger:set_primary_config(level, warning),
    io:format(user, "[e2e] configure~n", []),
    ok = load_and_configure(ConnOpts, JournalDir),
    io:format(user, "[e2e] ensure_all_started(imboy)~n", []),
    {ok, _Apps} = application:ensure_all_started(imboy),
    ok = await_ready(erlang:monotonic_time(millisecond) + 120000),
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
    Token = token_ds:encrypt_token(?U1),
    Body = jsone:encode(#{<<"gid">> => Gid, <<"member_uids">> => [?U2]}),
    Url =
        "http://127.0.0.1:" ++ integer_to_list(?HTTP_PORT) ++ "/api/v1/group_member/join",
    {ok, {{_, Status, _}, _Headers, RespBody}} = httpc:request(
        post,
        {Url, [{"authorization", "Bearer " ++ binary_to_list(Token)}], "application/json",
            binary_to_list(Body)},
        [],
        []
    ),
    {ok, Resp, _} = jsone:try_decode(list_to_binary(RespBody), []),
    0 = maps:get(<<"code">>, Resp),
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

    #{
        http_join_status => Status,
        joined_uid => lists:min(JoinedUids),
        join_mode => JoinMode,
        pg_member_count => 2,
        intents_left => 0,
        journal_status => imboy_journal:group_member_status(Gid, Tenant, Epoch, ?U2, 15000),
        wal_msg_seq => Seq,
        wal_recipients => Recipients
    }.

%%--------------------------------------------------------------------
%% app env（复刻 imboy_real_lifecycle_tests load_and_configure + journal 键）
%%--------------------------------------------------------------------
load_and_configure(_ConnOpts, JournalDir) ->
    %% 车道真实 sys.a3n.config 已由 peer 的 -config 启动参数加载（与
    %% make run 同机制，不外读/不打印内容，遵守密钥纪律），这里只覆盖
    %% E2E 专属键。PG/HTTP 端口、journal 等以车道配置为准。
    ok = application:load(imboy),
    ok = application:load(imboy_journal),
    %% --- E2E 覆盖（其余键保持车道配置原值）---
    ok = application:set_env(imboy, env, <<"test">>),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
    ok = application:set_env(imboy, http_port, ?HTTP_PORT),
    ok = application:set_env(imboy, auto_migrate, true),
    ok = application:set_env(imboy, drain_timeout_ms, 2000),
    ok = application:set_env(imboy, cluster_nodes, []),
    ok = application:set_env(imboy, dsync_enabled, false),
    %% journal 数据目录隔离（绝对路径，避免与未来 make run 共享同一 Ra 数据）。
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, JournalDir),
    ok.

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

%% os:cmd("env") 采集完整父环境（剥离 IMBOYENV）；剥离 bash 函数导出等伪条目。
parent_os_env_without_imboyenv() ->
    Lines = string:split(os:cmd("env"), "\n", all),
    [
        {K, V}
     || Line <- Lines,
        {K, V} <- [env_pair(Line)],
        K =/= [],
        K =/= "IMBOYENV"
    ].

env_pair(Line) ->
    case string:split(Line, "=") of
        [K, V] when is_list(K), is_list(V) ->
            case re:run(K, "^[A-Za-z_][A-Za-z0-9_]*$", [{capture, none}]) of
                match -> {K, V};
                _ -> {[], []}
            end;
        _ ->
            {[], []}
    end.

session_state(Uid, Did) ->
    #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"g">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    }.
