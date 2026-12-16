%%% @doc T06（ENTERPRISE_48H-RUN1）来源隔离查询 —— 真实 ibs_ 签名 HTTP
%%% 集成测试（AC-I3-1 / AC-I3-2）。
%%%
%%% 断言基准 = handler/logic/repo 实际行为（域翻转 INT-18/26/27 双域 +
%%% enterprise_group_source_grant 来源读断言 + INT-26 ibs_ 行集）：
%%%   * S1（sso system 995901，intbe02_sso_support 真实 ibs_ 全凭证 HMAC
%%%     签名链）经 INT-04 建群 → INT-26 列表含己建群且 item 带 status 键
%%%    （AC-I3-1：群 ID/名称/成员数/状态可分页）；
%%%   * S2（本卡专有系统 995911，无任何归属）列表恒空集；读 S1 群
%%%     INT-18/27 → 404 且响应体与读不存在的群 ID **逐字节相同**（不泄露
%%%     存在性，AC-I3-2）；
%%%   * 显式 manage 授权（repo grant_tx，C0 D-C-04）→ S2 立即可读且出现
%%%     在 S2 列表；revoke_tx → 立即 404 并从列表消失（现查 active，
%%%     无缓存通道）；
%%%   * S2 重放 S1 的 next_cursor → 400 invalid_request（CURSOR-V2
%%%     source_binds 既有机制，本卡补测试锁定）；
%%%   * 跨组织群 ID → 404；INT-27 升序 keyset 多页不重不漏；
%%%   * App（ib_int_）域读行为与现状一致（回归：D-C-01 不加断言；列表
%%%     origin 行集不含 ibs_ 群；读响应纯追加 status 键）。
%%%
%%% 载体：复用 intbe02_sso_support 基座（disposable marker PG
%%% INTBE02_INTTEST + 真 cowboy listener + 真中间件链 + 真签名客户端；
%%% 套件级 meck/S3 替身同 intbe02 全家），setup 阶段幂等补种本卡专有
%%% 夹具（9959 段 S2 系统/绑定/access key + S1 侧两条成员映射）。
%%% 执行：`bash /tmp/ent48h-c0/withlock http gmake eunit
%%% t=enterprise_group_source_read_pg_tests EUNIT_CONFIG=...`（真实监听
%%% 型套件走 withlock http 互斥）；PG env 门 `c_pg_env INTBE02_INTTEST`。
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

%% S1 侧补种映射（sso 已有 intapi-sso-ext-sub → H_A1）。
-define(SYS_EXT_M2, <<"ent48h-t06-ext-sub-m2">>).
-define(SYS_EXT_M3, <<"ent48h-t06-ext-sub-m3">>).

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
        {<<"T06-002 S2 INT-26 empty set without attribution">>, fun() ->
            t_s2_list_empty(State)
        end},
        {<<"T06-003 S2 INT-18/INT-27 404 body byte-equal to ghost">>, fun() ->
            t_s2_denied_equals_ghost(State)
        end},
        {<<"T06-004 explicit manage grant -> S2 readable + listed">>, fun() ->
            t_grant_enables(State)
        end},
        {<<"T06-005 revoke -> S2 immediately 404 and delisted">>, fun() ->
            t_revoke_immediate(State)
        end},
        {<<"T06-006 S2 replay of S1 next_cursor -> 400 invalid_request">>, fun() ->
            t_cross_source_cursor(State)
        end},
        {<<"T06-007 cross-org group id -> 404">>, fun() -> t_cross_org(State) end},
        {<<"T06-008 INT-27 ascending keyset pages no-dup no-loss">>, fun() ->
            t_members_pagination(State)
        end},
        {<<"T06-009 App domain read status quo locked (D-C-01)">>, fun() ->
            t_app_status_quo(State)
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
    %% S1 侧补两条成员映射（INT-04 多成员建群 / INT-27 多页用；
    %% H_A2/H_A3 已是 WS_A1 active 成员——intbe02 种子矩阵）
    H2 = intbe02_http_support:fixture(h_a2, State),
    H3 = intbe02_http_support:fixture(h_a3, State),
    SysAId = 995901,
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgA, SysAId, ?SYS_EXT_M2, H2]
    ),
    sql_q(
        State,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgA, SysAId, ?SYS_EXT_M3, H3]
    ),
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
    {Gid, _} = sys_create_group(State, s1(), <<"t06-list-own">>, [s1_ext(), ?SYS_EXT_M2]),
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

t_s2_list_empty(State) ->
    _ = sys_create_group(State, s1(), <<"t06-s2-empty">>, [s1_ext()]),
    R = sys_req(State, s2(), <<"GET">>, ?PATH_GROUPS, <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    %% S2 无归属：空集语义由 SQL 自然保持（不再硬编码空集）
    ?assertEqual([], maps:get(<<"items">>, Json)),
    ?assertEqual(false, maps:get(<<"has_more">>, Json)),
    ?assertEqual(null, maps:get(<<"next_cursor">>, Json)),
    ok.

%%%===================================================================
%%% T06-003：无权读 = 404 与不存在同体（AC-I3-2）
%%%===================================================================

t_s2_denied_equals_ghost(State) ->
    {Gid, _} = sys_create_group(State, s1(), <<"t06-ghost-eq">>, [s1_ext()]),
    GidBin = integer_to_binary(Gid),
    GhostBin = integer_to_binary(?GHOST_GROUP_ID),
    %% INT-18 详情：S2 读 S1 群 vs ghost —— body 逐字节相同
    R18 = sys_req(State, s2(), <<"GET">>, group_path(GidBin), <<"">>),
    R18G = sys_req(State, s2(), <<"GET">>, group_path(GhostBin), <<"">>),
    ?assertEqual(404, maps:get(status, R18), {r, R18}),
    ?assertEqual(404, maps:get(status, R18G), {r, R18G}),
    ?assertEqual(maps:get(body, R18G), maps:get(body, R18), {int18_body_diff, R18, R18G}),
    ?assertEqual(<<"resource_not_found">>, error_code(R18)),
    %% INT-27 成员：同判同体
    R27 = sys_req(State, s2(), <<"GET">>, members_path(GidBin), <<"?limit=50">>),
    R27G = sys_req(State, s2(), <<"GET">>, members_path(GhostBin), <<"?limit=50">>),
    ?assertEqual(404, maps:get(status, R27), {r, R27}),
    ?assertEqual(404, maps:get(status, R27G), {r, R27G}),
    ?assertEqual(maps:get(body, R27G), maps:get(body, R27), {int27_body_diff, R27, R27G}),
    ok.

%%%===================================================================
%%% T06-004/005：显式授权 / 撤权即时生效（现查 active，无缓存）
%%%===================================================================

t_grant_enables(State) ->
    {Gid, WsId} = sys_create_group(State, s1(), <<"t06-grant-on">>, [s1_ext()]),
    GidBin = integer_to_binary(Gid),
    %% 授权前：S2 读 404、不在 S2 列表
    ?assertEqual(
        404, maps:get(status, sys_req(State, s2(), <<"GET">>, group_path(GidBin), <<"">>))
    ),
    %% 显式 manage 授权（repo 原语；C0 D-C-04：HTTP 管理面未交付，测试直写）
    {ok, _} =
        enterprise_group_source_grant_repo:grant_tx(
            conn(State), Gid, org_a(State), WsId, <<"integration_system">>, ?SYS_B_ID, <<"manage">>
        ),
    %% 授权后立即可读（INT-18 详情 200 + status 键 + origin=null）
    R = sys_req(State, s2(), <<"GET">>, group_path(GidBin), <<"">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Detail = json(R),
    ?assertEqual(Gid, maps:get(<<"group_id">>, Detail)),
    ?assertEqual(1, maps:get(<<"status">>, Detail)),
    ?assertEqual(null, maps:get(<<"origin">>, Detail)),
    ?assert(maps:is_key(<<"member_count">>, Detail)),
    ?assert(maps:is_key(<<"members">>, Detail)),
    %% 且出现在 S2 列表（creator ∨ active manage 授权行集）
    RL = sys_req(State, s2(), <<"GET">>, ?PATH_GROUPS, <<"?limit=50">>),
    Items = maps:get(<<"items">>, json(RL)),
    Item = own_item(Items, Gid),
    ?assertEqual(1, maps:get(<<"status">>, Item)),
    %% INT-27 同步放行
    RM = sys_req(State, s2(), <<"GET">>, members_path(GidBin), <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, RM), {r, RM}),
    ok.

t_revoke_immediate(State) ->
    {Gid, WsId} = sys_create_group(State, s1(), <<"t06-revoke">>, [s1_ext()]),
    GidBin = integer_to_binary(Gid),
    {ok, created} =
        enterprise_group_source_grant_repo:grant_tx(
            conn(State), Gid, org_a(State), WsId, <<"integration_system">>, ?SYS_B_ID, <<"manage">>
        ),
    ?assertEqual(
        200,
        maps:get(status, sys_req(State, s2(), <<"GET">>, group_path(GidBin), <<"">>))
    ),
    %% revoke（幂等）→ 判定现查 status='active'：立即 404 + 从列表消失
    {ok, revoked} =
        enterprise_group_source_grant_repo:revoke_tx(
            conn(State), Gid, <<"integration_system">>, ?SYS_B_ID, <<"manage">>
        ),
    RR = sys_req(State, s2(), <<"GET">>, group_path(GidBin), <<"">>),
    ?assertEqual(404, maps:get(status, RR), {r, RR}),
    ?assertEqual(<<"resource_not_found">>, error_code(RR)),
    RL = sys_req(State, s2(), <<"GET">>, ?PATH_GROUPS, <<"?limit=50">>),
    Items = maps:get(<<"items">>, json(RL)),
    ?assertEqual(false, lists:member(Gid, [maps:get(<<"group_id">>, I) || I <- Items])),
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
            s1_ext(), ?SYS_EXT_M2, ?SYS_EXT_M3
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
%%% T06-009：App 域回归（现状锁定）
%%%===================================================================

t_app_status_quo(State) ->
    {Gid, _Ws} = sys_create_group(State, s1(), <<"t06-app-quo">>, [s1_ext()]),
    GidBin = integer_to_binary(Gid),
    HumanGid = intbe02_http_support:fixture(grp_human, State),
    HumanBin = integer_to_binary(HumanGid),
    %% App 列表：origin 行集不含 ibs_ 群与人类群（存量行为零变化）；
    %% item 纯追加 status 键（is_key 兼容，旧键不动）
    RA = app_req(State, <<"GET">>, ?PATH_GROUPS, <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, RA), {r, RA}),
    Items = maps:get(<<"items">>, json(RA)),
    Gids = [maps:get(<<"group_id">>, I) || I <- Items],
    ?assertEqual(false, lists:member(Gid, Gids), {ibs_group_in_app_list, Gids}),
    ?assertEqual(false, lists:member(HumanGid, Gids), {human_group_in_app_list, Gids}),
    lists:foreach(fun(I) -> ?assert(maps:is_key(<<"status">>, I)) end, Items),
    %% App 详情：org+ws 边界即读（现状不加来源断言）——ibs_ 群与人类群
    %% 均 200；详情响应纯追加 status 键
    RD1 = app_req(State, <<"GET">>, group_path(GidBin), <<"">>),
    ?assertEqual(200, maps:get(status, RD1), {r, RD1}),
    ?assertEqual(1, maps:get(<<"status">>, json(RD1))),
    RD2 = app_req(State, <<"GET">>, group_path(HumanBin), <<"">>),
    ?assertEqual(200, maps:get(status, RD2), {r, RD2}),
    ?assertEqual(1, maps:get(<<"status">>, json(RD2))),
    %% App 成员列表：现状不加断言 → 200
    RM = app_req(State, <<"GET">>, members_path(GidBin), <<"?limit=50">>),
    ?assertEqual(200, maps:get(status, RM), {r, RM}),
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
