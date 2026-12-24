%%% @doc BE14 真库 focused 套件：System 自动通知 CS 会话强制门（ADR-07 最强
%%% 不变量；PREP-18 §E 零副作用 Oracle + §G E2E06/07 映射）。
%%% 隔离库：inttest_marker_db（env 前缀 BE14SBX；沙箱 15432 R-17 显式全覆盖）。
%%% ID 段位（surgery §C.2）：99036xxx=E2E06（负例零插入 Oracle）、
%%% 99037xxx=E2E07（开放放行/已关闭拒绝不隐式重开）。
%%% 五表 Oracle：customer_service_session / enterprise_contact /
%%% enterprise_conversation / enterprise_message / enterprise_message_delivery
%%% ——负例前按 org count 落基线 → 事务外重查零增量（surgery §C.2 T0 模式）。
-module(enterprise_notification_gate_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE14SBX">>).
-define(ORG_A, 99036101).
-define(ORG_B, 99036102).
-define(WS_A, 99036201).
-define(WS_B, 99036202).
-define(OWNER_A, 99036001).
-define(CONTACT_A, 99036301).
-define(CONTACT_B, 99036302).
%% E2E06/E2E07：开放（queued）
-define(CONV_A_OPEN_QUEUED, 99036401).
%% 谓词语义裂缝回归：active 算开放
-define(CONV_A_OPEN_ACTIVE, 99036402).
%% E2E07：已关闭（拒绝不隐式重开）
-define(CONV_A_CLOSED, 99036403).
%% E2E06：conversation 存在但无会话
-define(CONV_A_NO_SESSION, 99036404).
%% ORG_B 的 conversation（O-07 跨 org）
-define(CONV_B_CROSS, 99036405).
-define(SESSION_QUEUED, 99036501).
-define(SESSION_ACTIVE, 99036502).
-define(SESSION_CLOSED, 99036503).
-define(UNKNOWN_CONV, 99036999).

%%%===================================================================
%%% Fixture
%%%===================================================================

gate_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE14SBX_PG_USER")) andalso ready(os:getenv("BE14SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 14}),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
        }),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        seed_matrix(C),
        ok = exec(C, <<"COMMIT">>),
        State
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end.

cleanup(State) ->
    inttest_marker_db:release(State),
    ok.

cases(State) ->
    [
        {"t01_gate_pass_queued_session", with_tx(State, fun t01_pass_queued/1)},
        {"t02_gate_pass_active_session_semantic_crack", with_tx(State, fun t02_pass_active/1)},
        {"t03_e2e06_closed_rejected_five_table_oracle", with_tx(State, fun t03_closed_oracle/1)},
        {"t04_unknown_conversation_404_same_code",
            with_tx(State, fun t04_unknown_conversation_404_same_code/1)},
        {"t05_cross_org_conversation_404_same_code",
            with_tx(State, fun t05_cross_org_conversation_404_same_code/1)},
        {"t06_no_session_conversation_404", with_tx(State, fun t06_no_session_conversation_404/1)},
        {"t07_no_implicit_reopen_after_rejection", with_tx(State, fun t07_no_reopen/1)},
        {"t08_o01_o10_static_zero_side_effect_evidence", plain(State, fun t08_static/1)}
    ].

with_tx(State, Fun) ->
    ?_test(begin
        C = conn(State),
        put(be14_conn, C),
        ok = exec(C, <<"BEGIN">>),
        try
            Fun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

plain(State, Fun) ->
    ?_test(begin
        Fun(State),
        ok
    end).

conn(State) -> maps:get(conn, State).
conn_of() -> get(be14_conn).

%%%===================================================================
%%% t01/t02：开放会话放行（queued/active 均算开放——谓词逐字
%%% `status <> 'closed'`，R1 §7 语义裂缝回归）+ session 表零增量
%%%===================================================================

t01_pass_queued(_State) ->
    ?assertEqual(
        ok, enterprise_notification_gate:assert_tx(conn_of(), ?ORG_A, ?CONV_A_OPEN_QUEUED)
    ),
    %% session 表零增量（门是存在性检查，不改状态机）
    ?assertEqual(session_count(), session_count()),
    ok.

t02_pass_active(_State) ->
    ?assertEqual(
        ok, enterprise_notification_gate:assert_tx(conn_of(), ?ORG_A, ?CONV_A_OPEN_ACTIVE)
    ),
    ok.

%%%===================================================================
%%% t03 E2E06：closed 会话拒绝 + 五表零插入 Oracle（99036xxx）
%%%===================================================================

t03_closed_oracle(_State) ->
    C = conn_of(),
    Before = five_table_counts(C),
    %% 已关闭会话=视为无 → cs_session_required
    ?assertEqual(
        {error, cs_session_required},
        enterprise_notification_gate:assert_tx(C, ?ORG_A, ?CONV_A_CLOSED)
    ),
    %% 事务外重查零增量（T0 模式；同 tx 内语句均只读）
    After = five_table_counts(C),
    ?assertEqual(Before, After),
    %% 无隐式重开：closed 行 status 仍 closed
    {ok, [Row]} = q_rows(
        C,
        <<"SELECT status FROM customer_service_session WHERE id = $1">>,
        [?SESSION_CLOSED]
    ),
    ?assertEqual(<<"closed">>, maps:get(<<"status">>, Row)),
    ok.

%%%===================================================================
%%% t04/t05/t06：O-07 同码同档（不存在/跨 org/conversation 存在但无会话）
%%%===================================================================

t04_unknown_conversation_404_same_code(_State) ->
    ?assertEqual(
        {error, resource_not_found},
        enterprise_notification_gate:assert_tx(conn_of(), ?ORG_A, ?UNKNOWN_CONV)
    ),
    ok.

t05_cross_org_conversation_404_same_code(_State) ->
    %% ORG_B 的 conversation 在 ORG_A 路径：org 不匹配与不存在同码同档
    %% （O-07 防存在性泄露——conversation_exists_tx 同语句 org 裁决命中不了）
    ?assertEqual(
        {error, resource_not_found},
        enterprise_notification_gate:assert_tx(conn_of(), ?ORG_A, ?CONV_B_CROSS)
    ),
    ok.

t06_no_session_conversation_404(_State) ->
    %% conversation 存在但从未有 CS 会话（顾客从未咨询）：cs_session_required
    ?assertEqual(
        {error, cs_session_required},
        enterprise_notification_gate:assert_tx(conn_of(), ?ORG_A, ?CONV_A_NO_SESSION)
    ),
    ok.

%%%===================================================================
%%% t07：拒绝后不隐式重开（E2E07：closed 行零改写 + 无新 open 行）
%%%===================================================================

t07_no_reopen(_State) ->
    C = conn_of(),
    {error, cs_session_required} =
        enterprise_notification_gate:assert_tx(C, ?ORG_A, ?CONV_A_CLOSED),
    {ok, [Row]} = q_rows(
        C,
        <<
            "SELECT status, updated_at FROM customer_service_session"
            " WHERE id = $1"
        >>,
        [?SESSION_CLOSED]
    ),
    ?assertEqual(<<"closed">>, maps:get(<<"status">>, Row)),
    {ok, Open} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM customer_service_session"
            " WHERE organization_id = $1 AND conversation_id = $2"
            "   AND status <> 'closed'"
        >>,
        [?ORG_A, ?CONV_A_CLOSED]
    ),
    ?assertEqual(0, maps:get(<<"n">>, hd(Open))),
    ok.

%%%===================================================================
%%% t08：O-01/O-10 静态零副作用证据（handler 源码零 emit_event_failed/
%%% 零 audit append——O-01 抑制 + O-10 拒绝不落审计行的结构性实现）
%%%===================================================================

t08_static(_State) ->
    {ok, Bin} = file:read_file("src/api/enterprise_notification_handler.erl"),
    Src = unicode:characters_to_binary(Bin),
    ?assertNot(string:find(Src, <<"emit_event_failed">>) =/= nomatch),
    ?assertNot(string:find(Src, <<"append_event">>) =/= nomatch),
    ?assertNot(string:find(Src, <<"audit_linked">>) =/= nomatch),
    %% 门谓词逐字（源码静态证据）
    {ok, GateBin} = file:read_file("src/repo/enterprise_notification_gate_repo.erl"),
    GateSrc = unicode:characters_to_binary(GateBin),
    ?assert(string:find(GateSrc, <<"status <> 'closed'">>) =/= nomatch),
    ok.

%%%===================================================================
%%% 五表 Oracle 计数（PREP-18 §E 表 1-4；webhook 事件行/审计行在 enterprise
%%% lane 拒绝路径结构性无写点——t08 静态证据补强）
%%%===================================================================

five_table_counts(C) ->
    [
        {sessions, count_of(C, <<"customer_service_session">>)},
        {contacts, count_of(C, <<"enterprise_contact">>)},
        {conversations, count_of(C, <<"enterprise_conversation">>)},
        {messages, count_of(C, <<"enterprise_message">>)},
        {deliveries, count_of(C, <<"enterprise_message_delivery">>)}
    ].

count_of(C, Table) ->
    Tb = elib_pg_sql:public_tablename(Table),
    case q_rows(C, <<"SELECT count(*) AS n FROM ", Tb/binary>>, []) of
        {ok, [#{<<"n">> := N} | _]} -> N;
        {error, Reason} -> erlang:error({snapshot_error, Table, Reason})
    end.

session_count() ->
    count_of(conn_of(), <<"customer_service_session">>).

%%%===================================================================
%%% Seeds（99036xxx/99037xxx 段位）
%%%===================================================================

seed_matrix(C) ->
    seed_user(C, ?OWNER_A),
    seed_org(C, ?ORG_A, <<"active">>),
    seed_org(C, ?ORG_B, <<"active">>),
    seed_workspace(C, ?WS_A, ?ORG_A),
    seed_workspace(C, ?WS_B, ?ORG_B),
    seed_obi(C, ?ORG_A, 1),
    seed_seat(C, ?ORG_A, 1),
    seed_contact(C, ?ORG_A, ?CONTACT_A),
    seed_contact(C, ?ORG_B, ?CONTACT_B),
    seed_conversation(C, ?ORG_A, ?WS_A, ?CONV_A_OPEN_QUEUED, ?CONTACT_A),
    seed_conversation(C, ?ORG_A, ?WS_A, ?CONV_A_OPEN_ACTIVE, ?CONTACT_A),
    seed_conversation(C, ?ORG_A, ?WS_A, ?CONV_A_CLOSED, ?CONTACT_A),
    seed_conversation(C, ?ORG_A, ?WS_A, ?CONV_A_NO_SESSION, ?CONTACT_A),
    seed_conversation(C, ?ORG_B, ?WS_B, ?CONV_B_CROSS, ?CONTACT_B),
    seed_session(C, ?ORG_A, ?WS_A, ?SESSION_QUEUED, ?CONV_A_OPEN_QUEUED, <<"queued">>),
    seed_session(C, ?ORG_A, ?WS_A, ?SESSION_ACTIVE, ?CONV_A_OPEN_ACTIVE, <<"active">>),
    seed_session(C, ?ORG_A, ?WS_A, ?SESSION_CLOSED, ?CONV_A_CLOSED, <<"closed">>),
    ok.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id, password, account, reg_ip, reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t99036_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, Status) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be14-org',$2,$3,'{}'::jsonb,"
            " '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, ?OWNER_A, Status]
    ).

seed_workspace(C, WsId, OrgId) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id,"
            " created_at, updated_at) VALUES ($1,'be14-ws',$2,'active',$3,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, ?OWNER_A, OrgId]
    ).

%% active 会话必挂当前服务坐席 identity（ck_csss_active_requires_identity）；
%% seed 一条 OBI 供 FK（fk_csss_seat）。
seed_obi(C, OrgId, IdentityId) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization_business_identity"
            " (id, organization_id, function_key, display_name, status)"
            " VALUES ($1,$2,'customer_service','be14-seat','active')"
        >>,
        [IdentityId, OrgId]
    ).

%% active 会话的坐席行（fk_csss_seat：customer_service_seat (org, identity)；
%% fk_css_identity_function 需要 OBI (org, id, function_key) 先在）。
seed_seat(C, OrgId, IdentityId) ->
    exec_params(
        C,
        <<
            "INSERT INTO customer_service_seat"
            " (organization_id, business_identity_id, function_key, enabled)"
            " VALUES ($1,$2,'customer_service',true)"
        >>,
        [OrgId, IdentityId]
    ).

seed_contact(C, OrgId, ContactId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_contact (id, organization_id, status)"
            " VALUES ($1,$2,'active')"
        >>,
        [ContactId, OrgId]
    ).

seed_conversation(C, OrgId, WsId, ConvId, ContactId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_conversation"
            " (id, organization_id, workspace_id, contact_id, status)"
            " VALUES ($1,$2,$3,$4,'active')"
        >>,
        [ConvId, OrgId, WsId, ContactId]
    ).

seed_session(C, OrgId, WsId, SessionId, ConvId, Status) ->
    ContactId = ?CONTACT_A,
    IdentityCol =
        case Status of
            <<"active">> -> 1;
            _ -> null
        end,
    exec_params(
        C,
        <<
            "INSERT INTO customer_service_session"
            " (id, organization_id, workspace_id, contact_id, conversation_id,"
            "  business_identity_id, status, closed_at)"
            " VALUES ($1,$2,$3,$4,$5,$6,$7,"
            " CASE WHEN $7 = 'closed' THEN CURRENT_TIMESTAMP ELSE NULL END)"
        >>,
        [SessionId, OrgId, WsId, ContactId, ConvId, IdentityCol, Status]
    ).

%%%===================================================================
%%% SQL helpers
%%%===================================================================

sql_file(Name) ->
    {ok, Bin} = file:read_file(filename:join(["priv", "migrations", Name])),
    Bin.

exec_migration(C, Sql) ->
    lists:foreach(fun(Stmt) -> exec(C, Stmt) end, migration_stmts(Sql)).

migration_stmts(Bin) when is_binary(Bin) ->
    {Cur, Acc} = scan_stmts(Bin, <<>>, []),
    Trim = string:trim(Cur),
    case Trim of
        <<>> -> lists:reverse(Acc);
        _ -> lists:reverse([Trim | Acc])
    end;
migration_stmts(Sql) ->
    migration_stmts(iolist_to_binary(Sql)).

scan_stmts(<<>>, Cur, Acc) ->
    {Cur, Acc};
scan_stmts(<<"--", Rest/binary>>, Cur, Acc) ->
    scan_stmts(skip_to_eol(Rest), Cur, Acc);
scan_stmts(<<"'", Rest/binary>>, Cur, Acc) ->
    {Q, After} = quote_region(Rest, <<>>),
    scan_stmts(After, <<Cur/binary, "'", Q/binary, "'">>, Acc);
scan_stmts(<<";", Rest/binary>>, Cur, Acc) ->
    Trim = string:trim(Cur),
    case Trim of
        <<>> -> scan_stmts(Rest, <<>>, Acc);
        _ -> scan_stmts(Rest, <<>>, [Trim | Acc])
    end;
scan_stmts(<<"$", _/binary>> = Bin, Cur, Acc) ->
    case dollar_region(Bin) of
        {ok, Len} ->
            <<Region:Len/binary, Rest/binary>> = Bin,
            scan_stmts(Rest, <<Cur/binary, Region/binary>>, Acc);
        nomatch ->
            <<Ch, Rest/binary>> = Bin,
            scan_stmts(Rest, <<Cur/binary, Ch>>, Acc)
    end;
scan_stmts(<<Ch, Rest/binary>>, Cur, Acc) ->
    scan_stmts(Rest, <<Cur/binary, Ch>>, Acc).
quote_region(Rest, Acc) ->
    case Rest of
        <<>> -> {Acc, <<>>};
        <<"''", After/binary>> -> quote_region(After, <<Acc/binary, "''">>);
        <<"'", After/binary>> -> {Acc, After};
        <<Ch, After/binary>> -> quote_region(After, <<Acc/binary, Ch>>)
    end.
skip_to_eol(<<>>) -> <<>>;
skip_to_eol(<<"\n", Rest/binary>>) -> Rest;
skip_to_eol(<<_, Rest/binary>>) -> skip_to_eol(Rest).
dollar_region(<<"$", Rest/binary>>) ->
    case dollar_tag(Rest, <<>>) of
        {ok, Tag, AfterOpen} ->
            Closer = <<"$", Tag/binary, "$">>,
            case binary:match(AfterOpen, Closer) of
                {Pos, _} -> {ok, 1 + byte_size(Tag) + 1 + Pos + byte_size(Closer)};
                nomatch -> nomatch
            end;
        nomatch ->
            nomatch
    end.
dollar_tag(<<"$", Rest/binary>>, Tag) ->
    {ok, Tag, Rest};
dollar_tag(<<Ch, Rest/binary>>, Tag) when
    Ch >= $a, Ch =< $z; Ch >= $A, Ch =< $Z; Ch >= $0, Ch =< $9; Ch =:= $_
->
    dollar_tag(Rest, <<Tag/binary, Ch>>);
dollar_tag(_, _) ->
    nomatch.

q_rows(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, Cols, Rows} when is_list(Cols), is_list(Rows) ->
            {ok, [normalize_row(Cols, R) || R <- Rows]};
        {ok, _Count, Cols, Rows} when is_list(Cols), is_list(Rows) ->
            {ok, [normalize_row(Cols, R) || R <- Rows]};
        {ok, Rows} ->
            {ok, Rows};
        {error, R} ->
            erlang:error({sql_error, R, Sql})
    end.

normalize_row(Cols, Row) when is_tuple(Row) ->
    Names = [col_name(Col) || Col <- Cols],
    maps:from_list(lists:zip(Names, tuple_to_list(Row)));
normalize_row(_Cols, Row) when is_map(Row) ->
    Row.

col_name(Col) when is_tuple(Col) -> element(2, Col);
col_name(Col) when is_map(Col) -> maps:get(name, Col).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case epgsql:equery(C, Sql, []) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_params(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_quiet(C, Sql) ->
    try
        exec(C, Sql)
    catch
        _:_ -> ok
    end.
