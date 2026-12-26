%%% @doc INT-57 POST /directory/persons/provision 参数级真实 HTTP+PG 测试
%%% （RUN IMBOY-OA-ZERO-TOUCH-V2 / P03-P04 首批；P06/P09 续扩 role/pending-link
%%% 与全清单）。断言基准=handler/logic 实际行为（DECISIONS D-03 判定链）。
%%%
%%% 夹具：intbe02_sso_support（ibs_ 凭证 995901 + binding→ORG_A）+ setup 种
%%% directory source 行 + enterprise_source_person / membership_source 行。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=…
%%% make eunit t=enterprise_directory_provision_param_http_tests`。
-module(enterprise_directory_provision_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/api/internal/v1/directory/persons/provision">>).
-define(SYS_ID, 995901).

%%%===================================================================
%%% Suite
%%%===================================================================

provision_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    Conn = maps:get(conn, State0),
    Org = intbe02_http_support:fixture(org_a, State0),
    Sso = maps:get(sso, State0),
    ExtOrg = maps:get(ext_org, Sso),
    %% BE21 夹具：directory source 行（authorize/pending 投影 JOIN 都要求
    %% enabled source 行；bootstrap 直插同源）。
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_directory_organization_source"
                " (integration_system_id, external_organization_id, organization_id,"
                "  enabled, source_version)"
                " VALUES ($1, $2, $3, true, 0)"
                " ON CONFLICT (source_kind, source_id, external_organization_id) DO NOTHING"
            >>,
            [?SYS_ID, ExtOrg, Org]
        ),
    State0#{prov_org => Org, prov_ext_org => ExtOrg}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-57">>, State),
    [
        {<<"INT-57-PARAM-001 B-create: new mobile -> user+claim+projection">>, fun() ->
            t_b_create(State)
        end},
        {<<"INT-57-PARAM-002 A-idempotent: same person same mobile -> linked">>, fun() ->
            t_a_idempotent(State)
        end},
        {<<"INT-57-PARAM-003 same key same body -> replay + header">>, fun() ->
            t_replay(State)
        end},
        {<<"INT-57-PARAM-004 unknown ext id -> not_synced">>, fun() -> t_not_synced(State) end},
        {<<"INT-57-PARAM-005 invalid mobile format -> per-person invalid">>, fun() ->
            t_invalid_mobile(State)
        end},
        {<<"INT-57-PARAM-006 removed person -> person_unavailable">>, fun() ->
            t_person_unavailable(State)
        end},
        {<<"INT-57-PARAM-007 linked person different mobile -> mobile_mismatch">>, fun() ->
            t_mobile_mismatch(State)
        end},
        {<<"INT-57-PARAM-008 existing unlinked user -> link_required">>, fun() ->
            t_link_required(State)
        end},
        {<<"INT-57-PARAM-009 +86 input normalizes to canonical storage">>, fun() ->
            t_plus86_normalize(State)
        end},
        {<<"INT-57-PARAM-010 missing idempotency key -> 400">>, fun() ->
            t_missing_key(State)
        end},
        {<<"INT-57-PARAM-011 envelope violations -> 400">>, fun() ->
            t_envelope_400(State)
        end},
        {<<"INT-57-PARAM-012 batch >100 -> 400">>, fun() -> t_over_100(State) end},
        {<<"INT-57-PARAM-013 application credential retired (R04) -> 401 invalid_credential">>,
            fun() ->
                t_app_credential_401(State)
            end},
        {<<"INT-57-PARAM-014 unknown external org header -> 403">>, fun() ->
            t_unknown_org_404(State)
        end},
        {<<"INT-57-PARAM-015 audit row written">>, fun() -> t_audit(State) end},
        {<<"INT-57-PARAM-016 mobile ambiguous (bare vs +86 users) -> conflict">>, fun() ->
            t_mobile_ambiguous(State)
        end},
        {<<"INT-57-PARAM-017 disabled account -> account_unavailable">>, fun() ->
            t_account_unavailable(State)
        end},
        {<<"INT-57-PARAM-018 user claimed by sibling person -> identity_taken_in_source">>, fun() ->
                t_identity_taken(State)
            end},
        {<<"INT-57-PARAM-019 mixed batch -> per-person outcomes in one commit">>, fun() ->
            t_mixed_batch(State)
        end},
        {<<"INT-57-PARAM-020 C-state re-provision refreshes one pending row">>, fun() ->
            t_pending_refresh(State)
        end},
        {<<"INT-57-PARAM-021 cross-key repoint merges two pairings -> identity_conflict">>, fun() ->
                t_pending_conflict(State)
            end},
        {<<"INT-57-PARAM-022 disabled source blocks consume, re-enable recovers">>, fun() ->
            t_pending_revoked(State)
        end},
        {<<"INT-57-PARAM-023 link_required burst monitor trips + metrics">>, fun() ->
            t_link_required_burst_monitor(State)
        end},
        {<<"INT-57-PARAM-024 mobile_ambiguous outcome counted">>, fun() ->
            t_mobile_ambiguous_monitor(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_b_create(State) ->
    Ext = <<"p3-new-1">>,
    Mobile = <<"13800000001">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_person(State, Ext, <<"active">>),
    Body = persons([{Ext, Mobile}]),
    R = post(State, Body, <<"p3-k1">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    [Item] = maps:get(<<"items">>, Json),
    ?assertEqual(<<"linked">>, maps:get(<<"status">>, Item), {item, Item, r, R}),
    ?assertEqual(1, maps:get(<<"linked">>, Json)),
    Uid = maps:get(<<"user_id">>, Item),
    ?assert(is_integer(Uid)),
    Conn = conn(State),
    %% user 行：+86 规范形/Human/启用/昵称=person display_name/source 标记
    {ok, [User]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT mobile, account_type, status, nickname, source FROM \"user\""
                " WHERE id=$1"
            >>,
            [Uid]
        ),
    ?assertEqual(Canon, maps:get(<<"mobile">>, User)),
    ?assertEqual(0, maps:get(<<"account_type">>, User)),
    ?assertEqual(1, maps:get(<<"status">>, User)),
    ?assertEqual(display_for(Ext), maps:get(<<"nickname">>, User)),
    ?assertEqual(<<"directory_provision">>, maps:get(<<"source">>, User)),
    %% person claim + 投影
    {ok, [Person]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [?SYS_ID, Ext]
        ),
    ?assertEqual(Uid, maps:get(<<"user_id">>, Person)),
    Org = prov_org(State),
    {ok, [Member]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT status, role FROM organization_member"
                " WHERE organization_id=$1 AND user_id=$2"
            >>,
            [Org, Uid]
        ),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Member)),
    ?assertEqual(<<"member">>, maps:get(<<"role">>, Member)),
    {ok, [Ms]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT projected_user_id, managed FROM enterprise_directory_membership_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND organization_id=$3"
            >>,
            [?SYS_ID, Ext, Org]
        ),
    ?assertEqual(Uid, maps:get(<<"projected_user_id">>, Ms)),
    ?assertEqual(true, maps:get(<<"managed">>, Ms)),
    ok.

t_a_idempotent(State) ->
    Ext = <<"p3-new-2">>,
    Mobile = <<"13800000002">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_person(State, Ext, <<"active">>),
    Body = persons([{Ext, Mobile}]),
    R1 = post(State, Body, <<"p3-k2">>),
    ?assertEqual(200, maps:get(status, R1), {r1, R1}),
    Uid = linked_uid(R1),
    ?assert(is_integer(Uid)),
    R2 = post(State, Body, <<"p3-k3">>),
    ?assertEqual(200, maps:get(status, R2), {r2, R2}),
    ?assertEqual(Uid, linked_uid(R2)),
    ?assertEqual(<<"claimed_existing">>, outcome(R2)),
    Conn = conn(State),
    {ok, [Cnt]} =
        elib_pg:query(
            Conn,
            <<"SELECT count(*)::int AS c FROM \"user\" WHERE mobile=$1">>,
            [Canon]
        ),
    ?assertEqual(1, maps:get(<<"c">>, Cnt)),
    ok.

t_replay(State) ->
    Ext = <<"p3-new-3">>,
    Body = persons([{Ext, <<"13800000003">>}]),
    R1 = post(State, Body, <<"p3-k4">>),
    ?assertEqual(200, maps:get(status, R1)),
    Body1 = maps:get(body, R1),
    R2 = post(State, Body, <<"p3-k4">>),
    ?assertEqual(200, maps:get(status, R2)),
    ?assertEqual(Body1, maps:get(body, R2)),
    Headers = maps:get(headers, R2),
    ?assert(maps:is_key(<<"idempotent-replayed">>, Headers), {no_hdr, Headers}),
    ok.

t_not_synced(State) ->
    Body = persons([{<<"p3-ghost">>, <<"13800000004">>}]),
    R = post(State, Body, <<"p3-k5">>),
    ?assertEqual(200, maps:get(status, R)),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"not_synced">>, maps:get(<<"status">>, Item)),
    ok.

t_invalid_mobile(State) ->
    seed_person(State, <<"p3-badfmt">>, <<"active">>),
    Body = persons([{<<"p3-badfmt">>, <<"not-a-number">>}]),
    R = post(State, Body, <<"p3-k6">>),
    ?assertEqual(200, maps:get(status, R)),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"invalid">>, maps:get(<<"status">>, Item)),
    ?assertEqual(<<"invalid_mobile">>, maps:get(<<"code">>, Item)),
    ok.

t_person_unavailable(State) ->
    seed_person(State, <<"p3-removed">>, <<"removed">>),
    Body = persons([{<<"p3-removed">>, <<"13800000005">>}]),
    R = post(State, Body, <<"p3-k7">>),
    ?assertEqual(200, maps:get(status, R)),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item)),
    ?assertEqual(<<"person_unavailable">>, maps:get(<<"code">>, Item)),
    ok.

t_mobile_mismatch(State) ->
    Ext = <<"p3-new-6">>,
    Mobile = <<"13800000006">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_person(State, Ext, <<"active">>),
    Body1 = persons([{Ext, Mobile}]),
    R1 = post(State, Body1, <<"p3-k8">>),
    ?assertEqual(200, maps:get(status, R1)),
    Body2 = persons([{Ext, <<"13900000006">>}]),
    R2 = post(State, Body2, <<"p3-k9">>),
    ?assertEqual(200, maps:get(status, R2)),
    Item = hd(maps:get(<<"items">>, json(R2))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item)),
    ?assertEqual(<<"mobile_mismatch">>, maps:get(<<"code">>, Item)),
    %% 账号 mobile 未被改（冻结 2）
    Conn = conn(State),
    {ok, [User]} =
        elib_pg:query(
            Conn,
            <<"SELECT mobile FROM \"user\" WHERE id=$1">>,
            [linked_uid(R1)]
        ),
    ?assertEqual(Canon, maps:get(<<"mobile">>, User)),
    ok.

t_link_required(State) ->
    Conn = conn(State),
    %% 既有未关联 Human 账号（+86 规范形=13800000099 的归一）
    LegacyMobile = <<"+86", (list_to_binary("13800000099"))/binary>>,
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO \"user\" (id, password, account, mobile, account_type, status,"
                " reg_ip, reg_cosv)"
                " VALUES (977301, 'x', 'p3-legacy-1', $1, 0, 1, '', 'fixture')"
                " ON CONFLICT (id) DO NOTHING"
            >>,
            [LegacyMobile]
        ),
    seed_person(State, <<"p3-legacy-p">>, <<"active">>),
    Body = persons([{<<"p3-legacy-p">>, <<"13800000099">>}]),
    R = post(State, Body, <<"p3-k10">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"link_required">>, maps:get(<<"status">>, Item), {item, Item}),
    ?assertEqual(977301, maps:get(<<"user_id">>, Item)),
    ok.

t_plus86_normalize(State) ->
    Ext = <<"p3-new-7">>,
    Mobile = <<"13800000007">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_person(State, Ext, <<"active">>),
    Body = persons([{Ext, Canon}]),
    R = post(State, Body, <<"p3-k11">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"linked">>, maps:get(<<"status">>, Item), {item, Item, r, R}),
    Conn = conn(State),
    {ok, [User]} =
        elib_pg:query(
            Conn,
            <<"SELECT mobile FROM \"user\" WHERE id=$1">>,
            [linked_uid(R)]
        ),
    ?assertEqual(Canon, maps:get(<<"mobile">>, User)),
    ok.

t_missing_key(State) ->
    R = intbe02_sso_support:sys_http(
        State, <<"POST">>, ?PATH, persons([{<<"p3-nk">>, <<"13800000010">>}]), #{}
    ),
    ?assertEqual(400, maps:get(status, R), {r, R}),
    ok.

t_envelope_400(State) ->
    Cases = [
        %% 缺 persons
        #{},
        %% 空批
        #{<<"persons">> => []},
        %% persons 非列表+多余键
        #{<<"persons">> => #{}, <<"extra">> => 1},
        %% 缺 mobile
        #{<<"persons">> => [#{<<"external_user_id">> => <<"x">>}]},
        %% 缺 external_user_id
        #{<<"persons">> => [#{<<"mobile">> => <<"13800000011">>}]},
        #{
            <<"persons">> => [
                #{<<"external_user_id">> => <<"x">>, <<"mobile">> => <<"13800000011">>}
            ],
            <<"extra">> => 1
            %% 信封多余键
        },
        %% external_user_id 含 NUL：PG text 不接受，必须信封 400 而非 500
        #{
            <<"persons">> => [
                #{<<"external_user_id">> => <<"x", 0>>, <<"mobile">> => <<"13800000011">>}
            ]
        }
    ],
    lists:foreach(
        fun(Body) ->
            R = post(State, Body, <<"p3-k12">>),
            ?assertEqual(400, maps:get(status, R), {body, Body, r, R})
        end,
        Cases
    ),
    ok.

t_over_100(State) ->
    Persons = [
        {iolist_to_binary(io_lib:format("p3-over-~3..0B", [N])), <<"1380000">>}
     || N <- lists:seq(1, 101)
    ],
    R = post(State, persons(Persons), <<"p3-k13">>),
    ?assertEqual(400, maps:get(status, R)),
    ok.

t_app_credential_401(State) ->
    %% R04 腿迁移：旧应用（App）凭证已整体退役 → 认证层即拒
    %% invalid_credential（401），原域门 404 不可达；负例意图不变
    %% （App 腿不可达本域面），断言前移到认证层。
    Headers = maps:merge(
        intbe02_http_support:auth(maps:get(cred_a, State)),
        intbe02_http_support:idem(<<"p3-k14">>)
    ),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"POST">>,
            ?PATH,
            persons([{<<"p3-app">>, <<"13800000012">>}]),
            Headers
        ),
    ?assertEqual(401, maps:get(status, R), {r, R}),
    ?assertEqual(<<"invalid_credential">>, error_code(R)),
    ok.

t_unknown_org_404(State) ->
    Extra = maps:merge(
        intbe02_http_support:idem(<<"p3-k15">>),
        #{<<"x-imboy-organization">> => <<"no-such-ext-org">>}
    ),
    R = intbe02_sso_support:sys_http(
        State, <<"POST">>, ?PATH, persons([{<<"p3-orgx">>, <<"13800000013">>}]), Extra
    ),
    %% BE17 后绑定不可达=边界拒绝（无 oracle 面收口为 403）
    ?assertEqual(403, maps:get(status, R), {r, R}),
    ok.

t_audit(State) ->
    Ext = <<"p3-new-8">>,
    Body = persons([{Ext, <<"13800000014">>}]),
    R = post(State, Body, <<"p3-k16">>),
    ?assertEqual(200, maps:get(status, R)),
    Conn = conn(State),
    {ok, [Audit]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT id FROM enterprise_audit_event"
                " WHERE action='directory.persons_provisioned'"
                " AND resource_type='directory_provision' ORDER BY id DESC LIMIT 1"
            >>,
            []
        ),
    ?assert(maps:is_key(<<"id">>, Audit)),
    ok.

t_mobile_ambiguous(State) ->
    %% 裸号与 +86 规范形两账号并存（uk_mobile 按字面唯一，两形不冲突；
    %% D-06 双形查重命中 ≠ 1 → 不可安全判定归属）。
    seed_legacy_user(State, 977302, <<"13800000056">>, 1),
    seed_legacy_user(State, 977303, <<"+8613800000056">>, 1),
    Ext = <<"p3-ambig">>,
    seed_person(State, Ext, <<"active">>),
    R = post(State, persons([{Ext, <<"13800000056">>}]), <<"p3-k17">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item), {item, Item}),
    ?assertEqual(<<"mobile_ambiguous">>, maps:get(<<"code">>, Item)),
    ok.

t_account_unavailable(State) ->
    %% 通道 1：既有未绑定账号被禁用（lookup 道，distinct_users_by_mobile）。
    seed_legacy_user(State, 977304, <<"+8613800000057">>, 0),
    Ext1 = <<"p3-disabled">>,
    seed_person(State, Ext1, <<"active">>),
    R1 = post(State, persons([{Ext1, <<"13800000057">>}]), <<"p3-k18">>),
    ?assertEqual(200, maps:get(status, R1), {r1, R1}),
    Item1 = hd(maps:get(<<"items">>, json(R1))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item1), {item1, Item1}),
    ?assertEqual(<<"account_unavailable">>, maps:get(<<"code">>, Item1)),
    %% 通道 2：已绑定账号生命周期失效（decide_claimed 道；与 claim guard 同谓词）。
    Ext2 = <<"p3-disabled-2">>,
    Mobile2 = <<"13800000058">>,
    seed_person(State, Ext2, <<"active">>),
    R2 = post(State, persons([{Ext2, Mobile2}]), <<"p3-k19">>),
    ?assertEqual(200, maps:get(status, R2), {r2, R2}),
    Uid = linked_uid(R2),
    Conn = conn(State),
    {ok, _} =
        elib_pg:query(Conn, <<"UPDATE \"user\" SET status=0 WHERE id=$1">>, [Uid]),
    R3 = post(State, persons([{Ext2, Mobile2}]), <<"p3-k20">>),
    ?assertEqual(200, maps:get(status, R3), {r3, R3}),
    Item3 = hd(maps:get(<<"items">>, json(R3))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item3), {item3, Item3}),
    ?assertEqual(<<"account_unavailable">>, maps:get(<<"code">>, Item3)),
    ok.

t_identity_taken(State) ->
    %% P1 正常建号并 claim；同源 P2 未 claim 但同手机号 → 撞已 claim 身份，
    %% 不接管、不建第二账号（D-03 identity_taken_in_source）。
    Ext1 = <<"p3-sib-1">>,
    Ext2 = <<"p3-sib-2">>,
    Mobile = <<"13800000059">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_person(State, Ext1, <<"active">>),
    R1 = post(State, persons([{Ext1, Mobile}]), <<"p3-k21">>),
    ?assertEqual(200, maps:get(status, R1), {r1, R1}),
    Item1 = hd(maps:get(<<"items">>, json(R1))),
    ?assertEqual(<<"linked">>, maps:get(<<"status">>, Item1), {item1, Item1}),
    seed_person(State, Ext2, <<"active">>),
    R2 = post(State, persons([{Ext2, Mobile}]), <<"p3-k22">>),
    ?assertEqual(200, maps:get(status, R2), {r2, R2}),
    Item = hd(maps:get(<<"items">>, json(R2))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item), {item, Item}),
    ?assertEqual(<<"identity_taken_in_source">>, maps:get(<<"code">>, Item)),
    Conn = conn(State),
    %% 未建第二账号；P2 仍未 claim。
    {ok, [Cnt]} =
        elib_pg:query(
            Conn,
            <<"SELECT count(*)::int AS c FROM \"user\" WHERE mobile=$1">>,
            [Canon]
        ),
    ?assertEqual(1, maps:get(<<"c">>, Cnt)),
    {ok, [P2]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [?SYS_ID, Ext2]
        ),
    ?assertEqual(null, maps:get(<<"user_id">>, P2)),
    ok.

t_mixed_batch(State) ->
    %% 一批四态（新建 / 未同步 / 格式非法 / C 态待本人登录）：整批单事务、
    %% 逐人结局独立，linked+conflicts=总数，四表断言。
    NewExt = <<"p3-mix-new">>,
    GhostExt = <<"p3-mix-ghost">>,
    BadExt = <<"p3-mix-bad">>,
    LegacyExt = <<"p3-mix-legacy">>,
    NewMobile = <<"13800000061">>,
    NewCanon = <<"+86", NewMobile/binary>>,
    LegacyUid = 977306,
    LegacyCanon = <<"+8613800000062">>,
    seed_legacy_user(State, LegacyUid, LegacyCanon, 1),
    seed_person(State, NewExt, <<"active">>),
    seed_person(State, BadExt, <<"active">>),
    seed_person(State, LegacyExt, <<"active">>),
    Body =
        persons([
            {NewExt, NewMobile},
            {GhostExt, <<"13800000064">>},
            {BadExt, <<"bad-mobile">>},
            {LegacyExt, <<"13800000062">>}
        ]),
    R = post(State, Body, <<"p3-k23">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Json = json(R),
    ?assertEqual(1, maps:get(<<"linked">>, Json)),
    ?assertEqual(3, maps:get(<<"conflicts">>, Json)),
    Items = maps:get(<<"items">>, Json),
    ?assertEqual(4, length(Items)),
    ByExt = maps:from_list([{maps:get(<<"external_user_id">>, I), I} || I <- Items]),
    ?assertEqual(<<"linked">>, maps:get(<<"status">>, maps:get(NewExt, ByExt))),
    ?assertEqual(<<"not_synced">>, maps:get(<<"status">>, maps:get(GhostExt, ByExt))),
    ?assertEqual(<<"invalid">>, maps:get(<<"status">>, maps:get(BadExt, ByExt))),
    ?assertEqual(<<"link_required">>, maps:get(<<"status">>, maps:get(LegacyExt, ByExt))),
    Conn = conn(State),
    %% 新建账号恰 1 个；C 态账号未改动且配对行备料。
    {ok, [NewCnt]} =
        elib_pg:query(
            Conn,
            <<"SELECT count(*)::int AS c FROM \"user\" WHERE mobile=$1">>,
            [NewCanon]
        ),
    ?assertEqual(1, maps:get(<<"c">>, NewCnt)),
    {ok, [Legacy]} =
        elib_pg:query(
            Conn,
            <<"SELECT mobile, status FROM \"user\" WHERE id=$1">>,
            [LegacyUid]
        ),
    ?assertEqual(LegacyCanon, maps:get(<<"mobile">>, Legacy)),
    ?assertEqual(1, maps:get(<<"status">>, Legacy)),
    {ok, [Link]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id, consumed_at FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND consumed_at IS NULL"
            >>,
            [?SYS_ID, LegacyExt]
        ),
    ?assertEqual(LegacyUid, maps:get(<<"user_id">>, Link)),
    ?assertEqual(null, maps:get(<<"consumed_at">>, Link)),
    ok.

t_pending_refresh(State) ->
    %% C 态重复 provision：原地续期同一活跃行（禁 DELETE+INSERT 造窗口）。
    Uid = 977307,
    Ext = <<"p3-pend-1">>,
    Mobile = <<"13800000063">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_legacy_user(State, Uid, Canon, 1),
    seed_person(State, Ext, <<"active">>),
    R1 = post(State, persons([{Ext, Mobile}]), <<"p3-k24">>),
    ?assertEqual(200, maps:get(status, R1), {r1, R1}),
    Item1 = hd(maps:get(<<"items">>, json(R1))),
    ?assertEqual(<<"link_required">>, maps:get(<<"status">>, Item1), {item1, Item1}),
    ?assertEqual(Uid, maps:get(<<"user_id">>, Item1)),
    Conn = conn(State),
    {RowId, E1, C1} = pending_row(Conn, Ext),
    ?assertEqual(Canon, C1),
    timer:sleep(100),
    R2 = post(State, persons([{Ext, Mobile}]), <<"p3-k25">>),
    ?assertEqual(200, maps:get(status, R2), {r2, R2}),
    Item2 = hd(maps:get(<<"items">>, json(R2))),
    ?assertEqual(<<"link_required">>, maps:get(<<"status">>, Item2), {item2, Item2}),
    {RowId2, E2, _C2} = pending_row(Conn, Ext),
    ?assertEqual(RowId, RowId2),
    ?assert(E2 > E1, {not_refreshed, E1, E2}),
    {ok, [Cnt]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT count(*)::int AS c FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND consumed_at IS NULL"
            >>,
            [?SYS_ID, Ext]
        ),
    ?assertEqual(1, maps:get(<<"c">>, Cnt)),
    ok.

%% PARAM-021（SEC-03）：把 E1 重指到 U2 的手机号会合并两个活跃配对
%% （E1↔U1 与 E2↔U2）——逐人 identity_conflict，整批 200、配对原样；
%% 绝不 500、绝不静默改绑。
t_pending_conflict(State) ->
    U1 = 995931,
    U2 = 995932,
    M1 = <<"13800000071">>,
    M2 = <<"13800000072">>,
    E1 = <<"p3-dual-1">>,
    E2 = <<"p3-dual-2">>,
    seed_legacy_user(State, U1, <<"+86", M1/binary>>, 1),
    seed_legacy_user(State, U2, <<"+86", M2/binary>>, 1),
    seed_person(State, E1, <<"active">>),
    seed_person(State, E2, <<"active">>),
    R1 = post(State, persons([{E1, M1}]), <<"p3-k26">>),
    ?assertEqual(
        <<"link_required">>,
        maps:get(<<"status">>, hd(maps:get(<<"items">>, json(R1)))),
        {r1, R1}
    ),
    R2 = post(State, persons([{E2, M2}]), <<"p3-k27">>),
    ?assertEqual(
        <<"link_required">>,
        maps:get(<<"status">>, hd(maps:get(<<"items">>, json(R2)))),
        {r2, R2}
    ),
    R3 = post(State, persons([{E1, M2}]), <<"p3-k28">>),
    ?assertEqual(200, maps:get(status, R3), {r3, R3}),
    Item = hd(maps:get(<<"items">>, json(R3))),
    ?assertEqual(<<"conflict">>, maps:get(<<"status">>, Item), {item, Item}),
    ?assertEqual(<<"identity_conflict">>, maps:get(<<"code">>, Item), {item, Item}),
    Conn = conn(State),
    {ok, Rows} =
        elib_pg:query(
            Conn,
            <<
                "SELECT external_user_id, user_id FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND consumed_at IS NULL AND external_user_id IN ($2,$3)"
                " ORDER BY external_user_id"
            >>,
            [?SYS_ID, E1, E2]
        ),
    ?assertEqual(
        [
            #{<<"external_user_id">> => E1, <<"user_id">> => U1},
            #{<<"external_user_id">> => E2, <<"user_id">> => U2}
        ],
        Rows
    ),
    ok.

%% PARAM-022（SEC-04）：来源停用（org source enabled=false）后登录收尾
%% 不得产生新 claim；恢复后下一次消费才落 claim（配对留活跃等恢复/过期）。
t_pending_revoked(State) ->
    Uid = 995933,
    Ext = <<"p3-pend-rev">>,
    Mobile = <<"13800000073">>,
    Canon = <<"+86", Mobile/binary>>,
    seed_legacy_user(State, Uid, Canon, 1),
    seed_person(State, Ext, <<"active">>),
    R = post(State, persons([{Ext, Mobile}]), <<"p3-k29">>),
    ?assertEqual(
        <<"link_required">>,
        maps:get(<<"status">>, hd(maps:get(<<"items">>, json(R)))),
        {r, R}
    ),
    Conn = conn(State),
    Org = prov_org(State),
    ok = set_org_source_enabled(Conn, Org, false),
    try
        ok = enterprise_directory_pending_link_logic:consume_for_user(Uid),
        ?assertEqual(null, person_uid(Conn, Ext)),
        ?assertEqual(1, pending_active(Conn, Ext))
    after
        ok = set_org_source_enabled(Conn, Org, true)
    end,
    ok = enterprise_directory_pending_link_logic:consume_for_user(Uid),
    ?assertEqual(Uid, person_uid(Conn, Ext)),
    ?assertEqual(1, pending_consumed(Conn, Ext)),
    ok.

set_org_source_enabled(Conn, Org, Enabled) ->
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "UPDATE enterprise_directory_organization_source SET enabled=$3"
                " WHERE integration_system_id=$1 AND organization_id=$2"
            >>,
            [?SYS_ID, Org, Enabled]
        ),
    ok.

%% SEC-10 探测防护（Final-Closeout）：link_required 触发爆发监控。
%% 阈值 env 调到 1 使单次结局必然越限；断言三件事——HTTP 结局不变（监控
%% 不阻塞业务）、ETS alerted 标记落位、三个 metric 计数器出现增量。
t_link_required_burst_monitor(State) ->
    ensure_metric_server(),
    %% 爆发表归属长命进程（boot 语义）：裸 eunit 无 imboy_app，由本套件进程
    %% 建表代偿；否则请求进程建表即随请求退出删表（跨请求计数无法累积）。
    ok = enterprise_security_monitor:boot_install(),
    Uid = 977311,
    Ext = <<"p3-burst-1">>,
    Mobile = <<"13800000091">>,
    seed_legacy_user(State, Uid, <<"+86", Mobile/binary>>, 1),
    seed_person(State, Ext, <<"active">>),
    Old = application:get_env(imboy, enterprise_int57_probe_threshold),
    ok = application:set_env(imboy, enterprise_int57_probe_threshold, 1),
    Before = counter_snapshot(),
    try
        R = post(State, persons([{Ext, Mobile}]), <<"p3-k31">>),
        ?assertEqual(200, maps:get(status, R), {r, R}),
        ?assertEqual(
            <<"link_required">>,
            maps:get(<<"status">>, hd(maps:get(<<"items">>, json(R)))),
            {r, R}
        ),
        Bucket = erlang:system_time(second) div 300,
        AlertKey = {alerted, int57, link_required, ?SYS_ID, prov_org(State), Bucket},
        ?assertMatch([{AlertKey, true}], ets:lookup(enterprise_security_monitor_burst, AlertKey)),
        After = counter_snapshot(),
        ?assert(counter_delta(After, Before, enterprise_int57_link_required_total) >= 1),
        ?assert(
            counter_delta(After, Before, enterprise_alert_int57_link_required_burst_total) >= 1
        ),
        ok
    after
        restore_env(enterprise_int57_probe_threshold, Old)
    end.

%% mobile_ambiguous 结局同样进计数与监控（PARAM-016 的种子形态）。
t_mobile_ambiguous_monitor(State) ->
    ensure_metric_server(),
    ok = enterprise_security_monitor:boot_install(),
    seed_legacy_user(State, 977312, <<"13800000092">>, 1),
    seed_legacy_user(State, 977313, <<"+8613800000092">>, 1),
    Ext = <<"p3-ambig-2">>,
    seed_person(State, Ext, <<"active">>),
    Before = counter_snapshot(),
    R = post(State, persons([{Ext, <<"13800000092">>}]), <<"p3-k32">>),
    ?assertEqual(200, maps:get(status, R), {r, R}),
    Item = hd(maps:get(<<"items">>, json(R))),
    ?assertEqual(<<"mobile_ambiguous">>, maps:get(<<"code">>, Item), {item, Item}),
    After = counter_snapshot(),
    ?assert(counter_delta(After, Before, enterprise_int57_mobile_ambiguous_total) >= 1),
    Bucket = erlang:system_time(second) div 300,
    Key = {int57, mobile_ambiguous, ?SYS_ID, prov_org(State), Bucket},
    {_, Count} = hd(ets:lookup(enterprise_security_monitor_burst, Key)),
    ?assert(Count >= 1),
    ok.

%% 裸 make eunit 不启动 imboy_sup：elib_metric gen_server 缺席（noproc）。
%% 监控代码自身 try/catch 兜底不受影响；断言 metric 前需就地拉起。
ensure_metric_server() ->
    case whereis(elib_metric) of
        undefined ->
            {ok, _} = elib_metric:start_link(),
            ok;
        _ ->
            ok
    end.

counter_snapshot() ->
    maps:get(counters, elib_metric:get_all_metrics()).

counter_delta(After, Before, Name) ->
    maps:get(Name, After, 0) - maps:get(Name, Before, 0).

restore_env(Key, undefined) ->
    application:unset_env(imboy, Key);
restore_env(Key, {ok, V}) ->
    ok = application:set_env(imboy, Key, V).

person_uid(Conn, Ext) ->
    {ok, [Row]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT user_id FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2"
            >>,
            [?SYS_ID, Ext]
        ),
    maps:get(<<"user_id">>, Row).

pending_active(Conn, Ext) ->
    pending_count(Conn, Ext, <<"consumed_at IS NULL">>).

pending_consumed(Conn, Ext) ->
    pending_count(Conn, Ext, <<"consumed_at IS NOT NULL">>).

pending_count(Conn, Ext, Predicate) ->
    Sql =
        <<
            "SELECT count(*)::int AS c FROM enterprise_directory_pending_link"
            " WHERE source_kind='integration_system' AND source_id=$1"
            " AND external_user_id=$2 AND "
        >>,
    {ok, [Row]} = elib_pg:query(Conn, <<Sql/binary, Predicate/binary>>, [?SYS_ID, Ext]),
    maps:get(<<"c">>, Row).

%%%===================================================================
%%% Helpers
%%%===================================================================

post(State, Body, Key) ->
    %% ibs_ 域必须走 sys_http（auth/1 仅对历史前缀走 signed_credential；ibs_ 走 Bearer 分支
    %% 不签名 → 401）。sys_http 内置 org 头 + signed_credential。
    intbe02_sso_support:sys_http(State, <<"POST">>, ?PATH, Body, intbe02_http_support:idem(Key)).

%% ibs_ 域请求一律经 intbe02_sso_support:sys_http/5（auth/1 仅对历史前缀走
%% 前缀；ibs_ 前缀走 Bearer 分支不签名 → 401）。

persons(Pairs) ->
    #{
        <<"persons">> => [
            #{<<"external_user_id">> => Ext, <<"mobile">> => Mobile}
         || {Ext, Mobile} <- Pairs
        ]
    }.

%% 夹具 person 行 display_name（=nickname 断言基准）。
display_for(Ext) ->
    Ext.

seed_person(State, Ext, Status) ->
    Conn = conn(State),
    %% payload_digest 必须与 provision 投影重建的 Spec digest 一致
    %% （00000177 同版本同 digest 守卫；与 sync project_claim 同口径）。
    SeedDigest =
        case
            enterprise_internal_idempotency:request_digest(
                <<"POST">>,
                <<"directory">>,
                #{
                    <<"version">> => 1,
                    <<"status">> => <<"active">>,
                    <<"department_external_ids">> => []
                }
            )
        of
            {ok, D} -> D;
            {error, _} -> repeat_digest()
        end,
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_source_person"
                " (integration_system_id, external_user_id, display_name, status, source_version)"
                " VALUES ($1, $2, $3, $4, 1)"
                " ON CONFLICT (source_kind, source_id, external_user_id) DO NOTHING"
            >>,
            [?SYS_ID, Ext, display_for(Ext), Status]
        ),
    {ok, _} =
        elib_pg:query(
            Conn,
            <<
                "INSERT INTO enterprise_directory_membership_source"
                " (integration_system_id, organization_id, external_user_id, managed,"
                "  source_version, payload_digest, status, projected_user_id,"
                "  department_external_ids)"
                " VALUES ($1, $2, $3, false, 1, $4, 'active', NULL, '[]')"
                " ON CONFLICT (source_kind, source_id, organization_id, external_user_id)"
                " DO NOTHING"
            >>,
            [?SYS_ID, prov_org(State), Ext, SeedDigest]
        ),
    ok.

repeat_digest() ->
    <<
        <<C>>
     || <<C>> <- binary:part(
            <<"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>, 0, 64
        )
    >>.

%% 既有历史账号（无绑定）：account_type=0、status 可控。
seed_legacy_user(State, Id, Mobile, Status) ->
    {ok, _} =
        elib_pg:query(
            conn(State),
            <<
                "INSERT INTO \"user\" (id, password, account, mobile, account_type, status,"
                " reg_ip, reg_cosv)"
                " VALUES ($1, 'x', $2, $3, 0, $4, '', 'fixture')"
                " ON CONFLICT (id) DO NOTHING"
            >>,
            [Id, <<"fixture-", (integer_to_binary(Id))/binary>>, Mobile, Status]
        ),
    ok.

%% 该 person 的活跃配对行（id, expires_at epoch, mobile_canonical）。
pending_row(Conn, Ext) ->
    {ok, [Row]} =
        elib_pg:query(
            Conn,
            <<
                "SELECT id, extract(epoch FROM expires_at)::float8 AS e, mobile_canonical"
                " FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND consumed_at IS NULL"
            >>,
            [?SYS_ID, Ext]
        ),
    {maps:get(<<"id">>, Row), maps:get(<<"e">>, Row), maps:get(<<"mobile_canonical">>, Row)}.

json(R) ->
    jsone:decode(maps:get(body, R)).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

conn(State) ->
    maps:get(conn, State).

prov_org(State) ->
    maps:get(prov_org, State).

linked_uid(R) ->
    Item = hd(maps:get(<<"items">>, json(R))),
    maps:get(<<"user_id">>, Item).

outcome(R) ->
    Item = hd(maps:get(<<"items">>, json(R))),
    maps:get(<<"outcome">>, Item).
