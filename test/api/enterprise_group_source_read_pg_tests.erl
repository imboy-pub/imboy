%%% @doc R06（IMBOY_Internal_API_ROOT）群域读面 —— 真实 ibs_ 签名 HTTP
%%% 集成测试（原 T06 ENTERPRISE_48H-RUN1 套件随契约 §5 翻转重写）。
%%%
%%% 断言基准 = handler/logic/repo 实际行为（显式授权依赖删除；读权 = org
%%% 绑定定位；INT-26 ibs_ 行集 = org 域全量 active workspace-scope 群）：
%%%   * S1（sso system 995901，intbe02_sso_support 真实 ibs_ 全凭证 HMAC
%%%     签名链）经 INT-04 建群 → INT-26 列表含己建群且 item 带 status 键
%%%    （AC-I3-1：群 ID/名称/成员数/状态可分页）；
%%%   * S2（本卡专有系统 995911）与 S1 同 org 域行集；读 S1 群 INT-18/27
%%%     → 200（org 绑定）；跨组织群 ID 仍在定位层 404（不泄露存在性，
%%%     AC-I3-2 语义保持）；
%%%   * 显式授权通道整体不存在（repo 模块 non_existing + 表落幕机械断言）；
%%%   * S2 重放 S1 的 next_cursor → 400 invalid_request（CURSOR-V2
%%%     source_binds 既有机制，锁定保持）；
%%%   * INT-27 升序 keyset 多页不重不漏；
%%%   * R06（IMBOY_Internal_API_ROOT，契约 §5 显式授权依赖删除）：读权 =
%%%     org 绑定定位（跨 org 404 掩蔽保持）；INT-26 ibs_ 行集=org 域全量
%%%     active workspace-scope 群（与 INT-28 projects 同判）；
%%%   * App（ib_int_）凭证在 internal 面 = 认证拒绝（R04 语义，必要拒绝
%%%     测试；contract §5 允许保留）。
%%%
%%% 载体：复用 intbe02_sso_support 基座（disposable marker PG
%%% INTBE02_INTTEST + 真 cowboy listener + 真中间件链 + 真签名客户端；
%%% 套件级 meck/S3 替身同 intbe02 全家），setup 阶段幂等补种本卡专有
%%% 夹具（9959 段 S2 系统/绑定/access key + S1 侧两条成员映射）。
%%% 执行：`IMBOYENV=test EUNIT_CONFIG=config/sys.intapi-test.config
%%% gmake eunit t=enterprise_group_source_read_pg_tests`。
-module(enterprise_group_source_read_pg_tests).

-include_lib("eunit/include/eunit.hrl").

%% T06 卡标（夹具标记用；marker 库 env 前缀由 intbe02_http_support 持有
%% = INTBE02_INTTEST，见模块头「载体」）。
-define(PREFIX, <<"ENT48H_T06">>).

-define(PATH_GROUPS, <<"/api/internal/v1/groups">>).
-define(WS_A1_KEY, ws_a1).

%% S1 = intbe02_sso_support 持有（995901/ibs_995902/intapi-sso-ext-org）。
%% S2 = 本卡专有（9959 段，与 sso 995901/995902 不冲突）。
-define(SYS_B_ID, 995911).
-define(SYS_B_NAME, <<"ent48h-t06-sys-b">>).
-define(SYS_B_EXT_ORG, <<"ent48h-t06-ext-org-b">>).
-define(SYS_B_KEY_ID, 995912).
-define(SYS_B_KEY_PREFIX, <<"ibs_995912">>).
-define(SYS_B_SECRET, <<"ent48h_t06_secret_b_0123456789abcdefgh">>).

%% 不存在的群 ID（ghost；984 段外空号，断言 404 同体）。
-define(GHOST_GROUP_ID, 995399999).

%%%===================================================================
%%% Suite
%%%===================================================================

group_source_read_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    try
        seed_t06(State0),
        State0
    catch
        Class:Reason:Stack ->
            intbe02_http_support:teardown_all(State0),
            erlang:raise(Class, Reason, Stack)
    end.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-18">>, State),
    ok = intbe02_http_support:cover(<<"INT-26">>, State),
    ok = intbe02_http_support:cover(<<"INT-27">>, State),
    ok = intbe02_http_support:cover(<<"INT-04">>, State),
    [
        {<<"T06-001 S1 INT-26 lists own new group with status key">>, fun() ->
            t_s1_list_own(State)
        end},
        {<<"R06-002 S2 INT-26 org-wide rowset (same set as S1)">>, fun() ->
            t_s2_list_org_wide(State)
        end},
        {<<"R06-003 S2 INT-18/INT-27 read S1 group by org binding">>, fun() ->
            t_s2_reads_by_org_binding(State)
        end},
        {<<"R06-004 no explicit grant channel exists (repo + table retired)">>, fun() ->
            t_no_grant_channel(State)
        end},
        {<<"T06-006 S2 replay of S1 next_cursor -> 400 invalid_request">>, fun() ->
            t_cross_source_cursor(State)
        end},
        {<<"T06-007 cross-org group id -> 404">>, fun() -> t_cross_org(State) end},
        {<<"T06-008 INT-27 ascending keyset pages no-dup no-loss">>, fun() ->
            t_members_pagination(State)
        end},
        {<<"R06-009 app credential on internal surface -> auth rejected">>, fun() ->
            t_app_credential_rejected(State)
        end}
    ].

%%%===================================================================
%%% 夹具补种（幂等；全部参数化 SQL）
%%%===================================================================

seed_t06(State) ->
    OrgA = intbe02_http_support:fixture(org_a, State),
    %% S2 系统 + 同 org 绑定（BE17 F-2 放宽门：enabled + org 钉住）
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,$2,$2,'active') ON CONFLICT (name) DO NOTHING"
        >>,
        [?SYS_B_ID, ?SYS_B_NAME]
    ),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
        >>,
        [?SYS_B_ID, ?SYS_B_EXT_ORG, OrgA]
    ),
    %% S2 access key（signing_secret_enc 与 sso support 同构：
    %% AES key = sha256(postgre_aes_key)）
    SecretEnc = encrypted_secret(?SYS_B_SECRET),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
            " VALUES ($1,$2,$3,'active',$4)"
            " ON CONFLICT (id) DO NOTHING"
        >>,
        [?SYS_B_KEY_ID, ?SYS_B_ID, ?SYS_B_KEY_PREFIX, SecretEnc]
    ),
    %% S1 侧多成员映射由 intbe02_sso_support 种子承载（ext_h2→H_A2、
    %% ext_h3→H_A3 同源 995901；uq_eesp_source_user 源内唯一——勿再补种
    %% 第二 ext 撞同用户）
    ok.

encrypted_secret(Secret) ->
    {ok, PageKey} = application:get_env(imboy, postgre_aes_key),
    AesKey = crypto:hash(sha256, PageKey),
    case elib_cipher:aes_gcm_encrypt(Secret, AesKey) of
        {ok, Enc} -> Enc;
        _ -> erlang:error(t06_key_encrypt_failed)
    end.

%%%===================================================================
%%% T06-001/002：INT-26 系统行集（AC-I3-1）
%%%===================================================================

t_s1_list_own(State) ->
    {Gid, _} = sys_create_group(State, s1(), <<"t06-list-own">>, [
        s1_ext(), intbe02_http_support:fixture(ext_h2, State)
    ]),
    R = sys_req(State, s1(), <<"GET">>, ?PATH_GROUPS, <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    Items = maps:get(<<"items">>, Json),
    Item = own_item(Items, Gid),
    %% AC-I3-1：群 ID/名称/状态/成员数全带；status 纯追加键（1=active）
    ?assertEqual(Gid, maps:get(<<"group_id">>, Item)),
    ?assertEqual(<<"t06-list-own">>, maps:get(<<"title">>, Item)),
    ?assertEqual(1, maps:get(<<"status">>, Item)),
    ?assertEqual(2, maps:get(<<"member_count">>, Item)),
    ?assert(maps:is_key(<<"workspace_id">>, Item)),
    ?assert(maps:is_key(<<"created_at">>, Item)),
    %% 信封分页键齐备（可分页）
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"limit">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ok.

t_s2_list_org_wide(State) ->
    {Gid, _} = sys_create_group(State, s1(), <<"t06-s2-orgwide">>, [s1_ext()]),
    R = sys_req(State, s2(), <<"GET">>, ?PATH_GROUPS, <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    %% R06：S2 与 S1 同 org 域行集（无 per-群归属过滤；与 INT-28 projects 同判）
    Items = maps:get(<<"items">>, Json),
    Item = own_item(Items, Gid),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Item)),
    ?assertEqual(1, maps:get(<<"status">>, Item)),
    ok.

%%%===================================================================
%%% R06-003：org 绑定读权（跨 org 掩蔽由 locate 层保持）
%%%===================================================================

t_s2_reads_by_org_binding(State) ->
    {Gid, _} = sys_create_group(State, s1(), <<"t06-org-binding">>, [s1_ext()]),
    GidBin = integer_to_binary(Gid),
    GhostBin = integer_to_binary(?GHOST_GROUP_ID),
    %% INT-18 详情：S2 读 S1 群 → 200（org 绑定）；ghost 仍 404 同体
    R18 = sys_req(State, s2(), <<"GET">>, group_path(GidBin), <<"">>),
    ?assertEqual(200, maps:get(status, R18), {r, R18}),
    Detail = json(R18),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Detail)),
    ?assertEqual(1, maps:get(<<"status">>, Detail)),
    ?assertEqual(null, maps:get(<<"origin">>, Detail)),
    R18G = sys_req(State, s2(), <<"GET">>, group_path(GhostBin), <<"">>),
    ?assertEqual(404, maps:get(status, R18G), {r, R18G}),
    ?assertEqual(<<"resource_not_found">>, error_code(R18G)),
    %% INT-27 成员：org 绑定放行
    R27 = sys_req(State, s2(), <<"GET">>, members_path(GidBin), <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, R27), {r, R27}),
    ok.

%%%===================================================================
%%% R06-004：显式授权通道整体不存在（契约 §5 允许的机械断言）
%%%===================================================================

t_no_grant_channel(State) ->
    ?assertEqual(non_existing, code:which(enterprise_group_source_grant_repo)),
    {ok, _, [{0}]} =
        epgsql:equery(
            conn(State),
            "SELECT count(*)::int FROM information_schema.tables "
            "WHERE table_schema='public' AND table_name='enterprise_group_source_grant'",
            []
        ),
    ok.

%%%===================================================================
%%% T06-006/007：游标来源绑定 + 跨组织
%%%===================================================================

t_cross_source_cursor(State) ->
    _ = sys_create_group(State, s1(), <<"t06-cursor-a">>, [s1_ext()]),
    _ = sys_create_group(State, s1(), <<"t06-cursor-b">>, [s1_ext()]),
    %% S1 签发 next_cursor（limit=1 + 至少 2 行保证 has_more=true）
    R1 = sys_req(State, s1(), <<"GET">>, ?PATH_GROUPS, <<"?limit=1">>),
    ?assertEqual(200, maps:get(status, R1), {r, R1}),
    P1 = json(R1),
    ?assertEqual(true, maps:get(<<"has_more">>, P1)),
    Cursor = maps:get(<<"next_cursor">>, P1),
    ?assert(is_binary(Cursor)),
    %% S2 重放 S1 游标 → source_binds 失配 → 400 invalid_request（既有机制）
    R2 = sys_req(State, s2(), <<"GET">>, ?PATH_GROUPS, <<"?limit=1&cursor=", Cursor/binary>>),
    ?assertEqual(400, maps:get(status, R2), {r, R2}),
    ?assertEqual(<<"invalid_request">>, error_code(R2)),
    %% S1 自己回放成功（同来源绑定合法续页）
    R1b = sys_req(State, s1(), <<"GET">>, ?PATH_GROUPS, <<"?limit=1&cursor=", Cursor/binary>>),
    ?assertEqual(200, maps:get(status, R1b), {r, R1b}),
    ok.

t_cross_org(State) ->
    GrpB = intbe02_http_support:fixture(grp_b, State),
    GidBin = integer_to_binary(GrpB),
    %% ORG_B 群对 S1（绑定 ORG_A）不可见：locate org 过滤 → 404
    R18 = sys_req(State, s1(), <<"GET">>, group_path(GidBin), <<"">>),
    ?assertEqual(404, maps:get(status, R18), {r, R18}),
    ?assertEqual(<<"resource_not_found">>, error_code(R18)),
    R27 = sys_req(State, s1(), <<"GET">>, members_path(GidBin), <<"?limit=50">>),
    ?assertEqual(404, maps:get(status, R27), {r, R27}),
    ok.

%%%===================================================================
%%% T06-008：INT-27 升序 keyset 多页（不重不漏）
%%%===================================================================

t_members_pagination(State) ->
    {Gid, _} =
        sys_create_group(State, s1(), <<"t06-pages">>, [
            s1_ext(),
            intbe02_http_support:fixture(ext_h2, State),
            intbe02_http_support:fixture(ext_h3, State)
        ]),
    Path = members_path(integer_to_binary(Gid)),
    All = page_all_members(State, Path, <<"?limit=1">>, [], 0),
    ?assertEqual(3, length(All), {members, All}),
    Uids = [maps:get(<<"user_id">>, M) || M <- All],
    ?assertEqual(length(lists:usort(Uids)), length(Uids), {dup_uids, Uids}),
    Expected = [intbe02_http_support:fixture(U, State) || U <- [h_a1, h_a2, h_a3]],
    ?assertEqual(lists:sort(Expected), lists:sort(Uids), {uids, Uids}),
    %% 每页行键封闭（user_id/role/created_at）
    lists:foreach(
        fun(M) ->
            lists:foreach(
                fun(Key) -> ?assert(maps:is_key(Key, M), {member_field_missing, Key}) end,
                [<<"user_id">>, <<"role">>, <<"created_at">>]
            )
        end,
        All
    ),
    ok.

page_all_members(State, Path, Qs, Acc, N) when N < 10 ->
    R = sys_req(State, s1(), <<"GET">>, Path, Qs),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    Page = maps:get(<<"items">>, Json),
    case maps:get(<<"has_more">>, Json) of
        true ->
            Next = maps:get(<<"next_cursor">>, Json),
            ?assert(is_binary(Next)),
            page_all_members(
                State, Path, <<"?limit=1&cursor=", Next/binary>>, Acc ++ Page, N + 1
            );
        false ->
            ?assertEqual(null, maps:get(<<"next_cursor">>, Json)),
            Acc ++ Page
    end;
page_all_members(_State, _Path, _Qs, _Acc, _N) ->
    erlang:error(t06_pagination_not_terminating).

%%%===================================================================
%%% R06-009：App 凭证 internal 面 = 认证拒绝（R04/R01 §3.3，必要拒绝测试）
%%%===================================================================

t_app_credential_rejected(State) ->
    {Gid, _Ws} = sys_create_group(State, s1(), <<"t06-app-quo">>, [s1_ext()]),
    GidBin = integer_to_binary(Gid),
    %% ib_int_ 凭证无兼容、无回退：internal 面唯一凭证域 = ibs_
    lists:foreach(
        fun({Path, Qs}) ->
            RA = app_req(State, <<"GET">>, Path, Qs),
            ?assertEqual(401, maps:get(status, RA), {r, RA}),
            ?assertEqual(<<"invalid_credential">>, error_code(RA))
        end,
        [
            {?PATH_GROUPS, <<"?limit=50">>},
            {group_path(GidBin), <<"">>},
            {members_path(GidBin), <<"?limit=50">>}
        ]
    ),
    ok.

%%%===================================================================
%%% HTTP helpers（真 ibs_ 全凭证 HMAC 签名链 / App 凭证）
%%%===================================================================

%% S1：intbe02_sso_support 持有的 sso system（995901）。
s1() ->
    #{
        prefix => <<"ibs_995902">>,
        secret => <<"intapi_sso_secret_0123456789abcdefghij">>,
        ext_org => <<"intapi-sso-ext-org">>,
        sys_id => 995901
    }.

%% S2：本卡专有系统（995911；seed_t06 落库）。
s2() ->
    #{
        prefix => ?SYS_B_KEY_PREFIX,
        secret => ?SYS_B_SECRET,
        ext_org => ?SYS_B_EXT_ORG,
        sys_id => ?SYS_B_ID
    }.

s1_ext() ->
    %% sso support 已种映射 intapi-sso-ext-sub → H_A1
    <<"intapi-sso-ext-sub">>.

sys_req(State, Sys, <<"GET">>, Path, Qs) ->
    Port = maps:get(port, State),
    Headers = #{
        <<"x-imboy-organization">> => maps:get(ext_org, Sys),
        signed_credential => full_credential(Sys)
    },
    intbe02_http_support:http(Port, <<"GET">>, <<Path/binary, Qs/binary>>, #{}, Headers);
sys_req(State, Sys, <<"POST">>, Path, Body) ->
    Port = maps:get(port, State),
    Headers = #{
        <<"x-imboy-organization">> => maps:get(ext_org, Sys),
        <<"idempotency-key">> => unique_idem(),
        signed_credential => full_credential(Sys)
    },
    intbe02_http_support:http(Port, <<"POST">>, Path, Body, Headers).

app_req(State, <<"GET">>, Path, Qs) ->
    Port = maps:get(port, State),
    Headers = intbe02_http_support:auth(maps:get(cred_a, State)),
    intbe02_http_support:http(Port, <<"GET">>, <<Path/binary, Qs/binary>>, #{}, Headers).

full_credential(Sys) ->
    <<(maps:get(prefix, Sys))/binary, ".", (maps:get(secret, Sys))/binary>>.

unique_idem() ->
    <<"ent48h-t06-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>.

%% S1 经 INT-04 建群（真 HTTP 真提交）：返回 {GroupId, WorkspaceId}。
sys_create_group(State, Sys, Title, MemberExts) ->
    WsId = intbe02_http_support:fixture(?WS_A1_KEY, State),
    Body = #{
        <<"workspace_id">> => WsId,
        <<"title">> => Title,
        <<"members">> => MemberExts,
        <<"owner_external_user_id">> => hd(MemberExts)
    },
    R = sys_req(State, Sys, <<"POST">>, ?PATH_GROUPS, Body),
    ?assertEqual(200, maps:get(status, R), {create_failed, Title, r, R}),
    Json = json(R),
    {maps:get(<<"group_id">>, Json), WsId}.

group_path(GidBin) ->
    <<?PATH_GROUPS/binary, "/", GidBin/binary>>.

members_path(GidBin) ->
    <<?PATH_GROUPS/binary, "/", GidBin/binary, "/members">>.

own_item(Items, Gid) ->
    case [I || I <- Items, maps:get(<<"group_id">>, I) =:= Gid] of
        [Item | _] -> Item;
        [] -> erlang:error({own_group_missing, Gid, items, Items})
    end.

conn(State) ->
    maps:get(conn, State).

org_a(State) ->
    intbe02_http_support:fixture(org_a, State).

json(R) ->
    jsone:decode(maps:get(body, R)).

error_code(R) ->
    Error = maps:get(<<"error">>, json(R)),
    maps:get(<<"code">>, Error).

%%%===================================================================
%%% SQL helpers（委托 intbe02_http_support）
%%%===================================================================

sql_q(State, Sql, Params) ->
    C = maps:get(conn, State),
    case elib_pg:query(C, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({t06_sql_error, Reason, Sql})
    end.
