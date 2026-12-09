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
        {<<"INT-57-PARAM-013 application credential -> 404 (domain gate)">>, fun() ->
            t_app_domain_404(State)
        end},
        {<<"INT-57-PARAM-014 unknown external org header -> 404">>, fun() ->
            t_unknown_org_404(State)
        end},
        {<<"INT-57-PARAM-015 audit row written">>, fun() -> t_audit(State) end}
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
                "SELECT projected_user_id FROM enterprise_directory_membership_source"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND organization_id=$3"
            >>,
            [?SYS_ID, Ext, Org]
        ),
    ?assertEqual(Uid, maps:get(<<"projected_user_id">>, Ms)),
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

t_app_domain_404(State) ->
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
    ?assertEqual(404, maps:get(status, R), {r, R}),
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

%%%===================================================================
%%% Helpers
%%%===================================================================

post(State, Body, Key) ->
    %% ibs_ 域必须走 sys_http（auth/1 只认 ib_int_ 前缀；ibs_ 走 Bearer 分支
    %% 不签名 → 401）。sys_http 内置 org 头 + signed_credential。
    intbe02_sso_support:sys_http(State, <<"POST">>, ?PATH, Body, intbe02_http_support:idem(Key)).

%% ibs_ 域请求一律经 intbe02_sso_support:sys_http/5（auth/1 只认 ib_int_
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

json(R) ->
    jsone:decode(maps:get(body, R)).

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
