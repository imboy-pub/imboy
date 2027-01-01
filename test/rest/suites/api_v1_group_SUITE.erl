-module(api_v1_group_SUITE).

-include_lib("common_test/include/ct.hrl").

%% RTF-07 / A6: first regression batch for the group domain, executed as a
%% real black-box HTTP flow against the Cowboy listener + scratch PostgreSQL.
%% Every expected envelope here is transcribed from the current code:
%%   src/api/group_handler.erl, src/api/group_member_handler.erl,
%%   src/logic/group_logic.erl, src/logic/group_member_logic.erl,
%%   src/ds/group_ds.erl, src/ds/group_member_ds.erl, elib_response.
%%
%% Notable real behaviours encoded here (verified in code, not invented):
%%   * Since 70a839f6, group/detail for a MISSING gid is fail-closed:
%%     HTTP 200 + code 403 and an empty payload. The live parent-resource
%%     predicate rejects it before the old empty lookup-success path.
%%   * dissolve uses the same lookup, so a nonexistent gid or a
%%     non-owner both end in "只有拥有者才能够解散该群，或者群已解散".
%%   * group_member/join requires current membership or an explicit
%%     public/open group policy, so a nonexistent gid fails authorization.
%%   * elib_response:error/4 places the human message in a TOP-LEVEL
%%     "field" envelope key, not inside payload.

-export([
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    group_001_create_detail_join_leave_dissolve/1,
    group_002_missing_token_rejected/1,
    group_003_dissolve_requires_owner_outider_join_denied/1,
    group_004_missing_gid_semantics/1,
    group_005_role_management_boundaries/1,
    group_006_join_validation_and_rejoin_idempotent/1,
    group_007_workspace_first_send/1,
    group_008_workspace_activation_recovery/1
]).

-define(ADD, <<"/api/v1/group/add">>).
-define(DETAIL, <<"/api/v1/group/detail">>).
-define(DISSOLVE, <<"/api/v1/group/dissolve">>).
-define(JOIN, <<"/api/v1/group_member/join">>).
-define(LEAVE, <<"/api/v1/group_member/leave">>).
-define(PAGE, <<"/api/v1/group_member/page">>).
-define(ROLE, <<"/api/v1/group_member/role">>).

all() ->
    [
        group_001_create_detail_join_leave_dissolve,
        group_002_missing_token_rejected,
        group_003_dissolve_requires_owner_outider_join_denied,
        group_004_missing_gid_semantics,
        group_005_role_management_boundaries,
        group_006_join_validation_and_rejoin_idempotent,
        group_007_workspace_first_send,
        group_008_workspace_activation_recovery
    ].

init_per_suite(Config0) ->
    ok = rest_fixture:ensure_ct_priv_alias(),
    Config = eunit_runner:ct_suite_setup(Config0),
    ok = application:set_env(imboy, api_auth_switch, <<"on">>),
    %% GROUP cases log in 14 fixture users per run; the passport per-IP
    %% bucket default (10/min) would answer 429 to later logins. Capacity
    %% configuration for the test environment, not a bypass of any
    %% behavior under test (rate limiting is not in this batch's list).
    ok = rest_fixture:ensure_login_throttle_capacity(),
    Port = ranch:get_port(imboy_listener),
    _ = rest_fixture:ensure_sign_key(),
    [{http_port, Port} | Config].

end_per_suite(Config) ->
    eunit_runner:ct_suite_cleanup(Config).

%% ===================================================================
%% GROUP-001 Happy Path: owner creates a group, reads its detail,
%% invites a member, the member sees the member page, leaves again,
%% and the owner dissolves the group; the detail afterwards reflects
%% the deleted row with an empty payload.
%% ===================================================================
group_001_create_detail_join_leave_dissolve(Config) ->
    Owner = login_user(Config),
    Member = login_user(Config),

    AddResp = group_add(Config, Owner),
    Gid = extract_gid(AddResp),

    DetailResp = group_detail(Config, Owner, Gid),
    JoinResp = group_join(Config, Owner, Gid, Member),
    ok = rest_fixture:prepare_group_cutover(Gid),
    PageResp = member_page(Config, Member, Gid),
    LeaveResp = group_leave(Config, Member, Gid),
    PageAfterLeaveResp = await_member_page_after_leave(Config, Member, Gid, 40),
    DissolveResp = group_dissolve(Config, Owner, Gid),
    DetailAfterResp = await_group_detail_after_dissolve(Config, Owner, Gid, 40),

    verify(
        <<"GROUP-001">>,
        <<"GET">>,
        group_detail_path(Gid),
        <<>>,
        DetailAfterResp,
        #{<<"http_status">> => 200, <<"code">> => 403, <<"payload">> => <<"{} (access denied)">>},
        fun(Resp) ->
            assert_group_add(AddResp, Owner, Gid),
            assert_group_detail(DetailResp, Gid, Owner),
            assert_member_join(JoinResp, Gid, Member),
            common_assertions(PageResp),
            rest_assert:json_contains(#{<<"code">> => 0}, PageResp),
            rest_assert:predicate(
                [<<"payload">>, <<"list">>],
                fun(L) -> list_contains_user(L, uid(Member)) end,
                PageResp
            ),
            common_assertions(LeaveResp),
            rest_assert:json_contains(
                #{
                    <<"code">> => 0,
                    <<"msg">> => <<"success.">>,
                    <<"payload">> => #{<<"gid">> => Gid}
                },
                LeaveResp
            ),
            common_assertions(PageAfterLeaveResp),
            rest_assert:json_contains(
                #{<<"code">> => 1, <<"msg">> => <<"你不是群成员"/utf8>>}, PageAfterLeaveResp
            ),
            common_assertions(DissolveResp),
            rest_assert:json_contains(
                #{
                    <<"code">> => 0,
                    <<"msg">> => <<"success.">>,
                    <<"payload">> => #{<<"gid">> => Gid}
                },
                DissolveResp
            ),
            %% 70a839f6 requires a live parent group before detail access.
            %% A deleted group must remain denied, never an empty success.
            common_assertions(Resp),
            assert_missing_group_denied(Resp)
        end
    ).

%% ===================================================================
%% GROUP-002 Authentication: group/detail without any Authorization
%% header is rejected at the JWT boundary (HTTP 401, envelope code 401,
%% ERR_TOKEN_MISSING); a garbage Bearer token is also rejected with 401
%% and envelope code 706 (ERR_TOKEN_MALFORMED).
%% ===================================================================
group_002_missing_token_rejected(Config) ->
    Did = rest_fixture:unique_id(<<"d">>),
    UnsignedHeaders = rest_fixture:signed_headers(Did, rest_fixture:sign_key()),
    Path = group_detail_path(missing_gid()),

    MissingResp = rest_client:request(
        ?config(http_port, Config), <<"GET">>, Path, <<>>, UnsignedHeaders
    ),
    GarbageHeaders = UnsignedHeaders#{<<"authorization">> => <<"Bearer garbage-not-a-jwt">>},
    GarbageResp = rest_client:request(
        ?config(http_port, Config), <<"GET">>, Path, <<>>, GarbageHeaders
    ),

    verify(
        <<"GROUP-002">>,
        <<"GET">>,
        Path,
        <<>>,
        MissingResp,
        #{<<"http_status">> => 401, <<"code">> => 401},
        fun(Resp) ->
            rest_assert:status(401, Resp),
            rest_assert:header_contains(<<"content-type">>, <<"application/json">>, Resp),
            rest_assert:json_contains(
                #{<<"code">> => 401, <<"msg">> => <<"未登录，请先登录"/utf8>>}, Resp
            ),
            rest_assert:status(401, GarbageResp),
            rest_assert:json_contains(#{<<"code">> => 706}, GarbageResp)
        end
    ).

%% ===================================================================
%% GROUP-003 Authorization: only the owner may dissolve (non-owner gets
%% the owner-only business error and the group survives), and an
%% outsider who is not a group member cannot invite others via
%% group_member/join ("你不是群成员").
%% ===================================================================
group_003_dissolve_requires_owner_outider_join_denied(Config) ->
    Owner = login_user(Config),
    Member = login_user(Config),
    Outsider = login_user(Config),

    AddResp = group_add(Config, Owner),
    Gid = extract_gid(AddResp),
    _ = group_join(Config, Owner, Gid, Member),

    OutsiderJoinReq = #{<<"gid">> => Gid, <<"member_uids">> => [uid_bin(Member)]},
    OutsiderJoinResp = post(Config, Outsider, ?JOIN, OutsiderJoinReq),
    DissolveByMemberReq = #{<<"gid">> => Gid},
    DissolveByMemberResp = post(Config, Member, ?DISSOLVE, DissolveByMemberReq),
    DetailResp = group_detail(Config, Member, Gid),

    verify(
        <<"GROUP-003">>,
        <<"POST">>,
        ?DISSOLVE,
        DissolveByMemberReq,
        DissolveByMemberResp,
        #{
            <<"http_status">> => 200,
            <<"code">> => 1,
            <<"msg">> => <<"只有拥有者才能够解散该群，或者群已解散"/utf8>>
        },
        fun(Resp) ->
            common_assertions(OutsiderJoinResp),
            rest_assert:json_contains(
                #{<<"code">> => 1, <<"msg">> => <<"你不是群成员"/utf8>>}, OutsiderJoinResp
            ),
            common_assertions(Resp),
            rest_assert:json_contains(
                #{
                    <<"code">> => 1,
                    <<"msg">> => <<"只有拥有者才能够解散该群，或者群已解散"/utf8>>,
                    <<"payload">> => #{}
                },
                Resp
            ),
            %% The denied dissolve must not have removed the group.
            common_assertions(DetailResp),
            rest_assert:json_contains(#{<<"payload">> => #{<<"id">> => Gid}}, DetailResp)
        end
    ).

%% ===================================================================
%% GROUP-004 Not Found semantics for a gid that never existed:
%%   * detail answers success with an EMPTY payload (missing row is an
%%     empty map, not an error),
%%   * dissolve ends in the owner-only error (owner_uid defaults to 0),
%%   * join ends in "你不是群成员": a missing group has no open policy.
%% ===================================================================
group_004_missing_gid_semantics(Config) ->
    Owner = login_user(Config),
    Gid = missing_gid(),

    DetailResp = group_detail(Config, Owner, Gid),

    DissolveReq = #{<<"gid">> => Gid},
    DissolveResp = post(Config, Owner, ?DISSOLVE, DissolveReq),

    SelfJoinReq = #{<<"gid">> => Gid, <<"member_uids">> => [uid_bin(Owner)]},
    SelfJoinResp = post(Config, Owner, ?JOIN, SelfJoinReq),

    verify(
        <<"GROUP-004">>,
        <<"POST">>,
        ?DISSOLVE,
        DissolveReq,
        DissolveResp,
        #{
            <<"http_status">> => 200,
            <<"code">> => 1,
            <<"msg">> => <<"只有拥有者才能够解散该群，或者群已解散"/utf8>>
        },
        fun(Resp) ->
            common_assertions(DetailResp),
            assert_missing_group_denied(DetailResp),
            common_assertions(Resp),
            rest_assert:json_contains(
                #{
                    <<"code">> => 1,
                    <<"msg">> => <<"只有拥有者才能够解散该群，或者群已解散"/utf8>>,
                    <<"payload">> => #{}
                },
                Resp
            ),
            common_assertions(SelfJoinResp),
            rest_assert:json_contains(
                #{<<"code">> => 1, <<"msg">> => <<"你不是群成员"/utf8>>}, SelfJoinResp
            )
        end
    ).

%% ===================================================================
%% GROUP-005 Role management: a plain member cannot change roles, the
%% owner promotes the member to admin, and an out-of-range role value
%% is rejected by parameter validation before any permission check.
%% ===================================================================
group_005_role_management_boundaries(Config) ->
    Owner = login_user(Config),
    Member = login_user(Config),
    Stranger = login_user(Config),

    AddResp = group_add(Config, Owner),
    Gid = extract_gid(AddResp),
    _ = group_join(Config, Owner, Gid, Member),
    ok = rest_fixture:prepare_group_cutover(Gid),

    MemberRoleReq = #{
        <<"gid">> => Gid,
        <<"user_id">> => uid(Member),
        <<"role">> => 3,
        <<"request_id">> => <<"rest-group-member-role-0001">>
    },
    MemberRoleResp = post(Config, Member, ?ROLE, MemberRoleReq),

    OwnerRoleReq = #{
        <<"gid">> => Gid,
        <<"user_id">> => uid(Member),
        <<"role">> => 3,
        <<"request_id">> => <<"rest-group-owner-role-0001">>
    },
    OwnerRoleResp = post(Config, Owner, ?ROLE, OwnerRoleReq),

    BadRoleReq = #{<<"gid">> => Gid, <<"user_id">> => uid(Member), <<"role">> => 9},
    BadRoleResp = post(Config, Stranger, ?ROLE, BadRoleReq),

    verify(
        <<"GROUP-005">>,
        <<"POST">>,
        ?ROLE,
        OwnerRoleReq,
        OwnerRoleResp,
        #{<<"http_status">> => 200, <<"code">> => 0},
        fun(Resp) ->
            rest_assert:status(403, MemberRoleResp),
            rest_assert:json_contains(
                #{<<"code">> => 403, <<"msg">> => <<"group_role_change_denied">>},
                MemberRoleResp
            ),
            common_assertions(Resp),
            rest_assert:json_contains(
                #{
                    <<"code">> => 0,
                    <<"msg">> => <<"success.">>,
                    <<"payload">> => #{<<"gid">> => Gid, <<"user_id">> => uid(Member)}
                },
                Resp
            ),
            %% The range guard runs before the permission gate, so even a
            %% non-member stranger gets the parameter error.
            common_assertions(BadRoleResp),
            rest_assert:json_contains(
                #{
                    <<"code">> => 1,
                    <<"msg">> => <<"角色值必须为1、2、3或5；群主角色只能通过转让变更"/utf8>>
                },
                BadRoleResp
            )
        end
    ).

%% ===================================================================
%% GROUP-006 Validation + idempotent re-join: parameter errors of
%% group_member/join (each exercised by a distinct fresh caller to stay
%% clear of the per-caller three-second throttle), then owner invites a
%% member and the member re-joins himself — the upsert answers code 0
%% with the unchanged member list (documented idempotency).
%% ===================================================================
group_006_join_validation_and_rejoin_idempotent(Config) ->
    Owner = login_user(Config),
    Member = login_user(Config),
    EmptyCaller = login_user(Config),
    BadListCaller = login_user(Config),
    ZeroGidCaller = login_user(Config),

    EmptyReq = #{<<"gid">> => missing_gid(), <<"member_uids">> => []},
    EmptyResp = post(Config, EmptyCaller, ?JOIN, EmptyReq),

    BadListReq = #{<<"gid">> => missing_gid(), <<"member_uids">> => 42},
    BadListResp = post(Config, BadListCaller, ?JOIN, BadListReq),

    ZeroGidReq = #{<<"gid">> => 0, <<"member_uids">> => [uid_bin(Owner)]},
    ZeroGidResp = post(Config, ZeroGidCaller, ?JOIN, ZeroGidReq),

    AddResp = group_add(Config, Owner),
    Gid = extract_gid(AddResp),
    JoinResp = group_join(Config, Owner, Gid, Member),
    ReJoinReq = #{<<"gid">> => Gid, <<"member_uids">> => [uid_bin(Member)]},
    ReJoinResp = post(Config, Member, ?JOIN, ReJoinReq),

    verify(
        <<"GROUP-006">>,
        <<"POST">>,
        ?JOIN,
        ReJoinReq,
        ReJoinResp,
        #{<<"http_status">> => 200, <<"code">> => 0},
        fun(Resp) ->
            common_assertions(EmptyResp),
            rest_assert:json_contains(
                #{<<"code">> => 1, <<"msg">> => <<"member_uids 不能为空"/utf8>>}, EmptyResp
            ),
            common_assertions(BadListResp),
            rest_assert:json_contains(
                #{<<"code">> => 1, <<"msg">> => <<"member_uids 必须是list"/utf8>>}, BadListResp
            ),
            common_assertions(ZeroGidResp),
            rest_assert:json_contains(
                #{<<"code">> => 1, <<"msg">> => <<"group id 格式有误"/utf8>>}, ZeroGidResp
            ),
            assert_group_add(AddResp, Owner, Gid),
            assert_member_join(JoinResp, Gid, Member),
            common_assertions(Resp),
            rest_assert:json_contains(
                #{<<"code">> => 0, <<"payload">> => #{<<"gid">> => Gid}}, Resp
            ),
            rest_assert:predicate(
                [<<"payload">>, <<"member_list">>],
                fun(L) -> list_contains_user(L, uid(Member)) end,
                Resp
            )
        end
    ).

%% Real HTTP creation and first Journal send. No prepare_group or manual
%% activation; actual authenticated member receipt, parent roles and PG projection.
group_007_workspace_first_send(Config) ->
    Owner = login_user(Config),
    Member = login_user(Config),
    Outsider = login_user(Config),
    OwnerId = uid(Owner),
    MemberId = uid(Member),
    OutsiderId = uid(Outsider),
    Workspace = seed_activation_workspace(OwnerId, MemberId),
    Wal = wal_eunit_support:install([OwnerId, MemberId, OutsiderId]),
    try
        Body = #{<<"scope">> => <<"workspace">>, <<"workspace_id">> => Workspace,
            <<"member_uids">> => [uid_bin(Member)], <<"title">> => <<"workspace first send">>},
        Request = Body#{<<"request_id">> => elib_id:gen("group_activation_receipt")},
        Receipt = post(Config, Owner, ?ADD, Request),
        Gid = extract_gid(Receipt),
        %% Assert first send with real Ra capability and no manual fixture activation.
        assert_workspace_first_send(Gid, OwnerId, MemberId, OutsiderId, Wal),
        %% Respect the product's 3s throttle; the legacy entry is independent.
        timer:sleep(3100),
        Legacy = post(Config, Owner, ?ADD, Body),
        Gid2 = extract_gid(Legacy),
        true = Gid2 =/= Gid,
        assert_workspace_first_send(Gid2, OwnerId, MemberId, OutsiderId, Wal),
        verify(<<"GROUP-007">>, <<"POST">>, ?ADD, Request, Receipt,
            #{<<"http_status">> => 200, <<"code">> => 0},
            fun(Resp) ->
                common_assertions(Legacy),
                rest_assert:json_contains(#{<<"code">> => 0}, Legacy),
                common_assertions(Resp),
                rest_assert:json_contains(#{<<"code">> => 0}, Resp)
            end)
    after
        wal_eunit_support:cleanup(Wal)
    end.

%% Run only in this suite's owned isolated Backend/PG/Journal. Suspend the
%% actual coordinator (not a fake authority), accept creation durably, and
%% verify first send remains unavailable until normal recovery. No manual
%% activation/fence creation is performed by the test.
group_008_workspace_activation_recovery(Config) ->
    Owner = login_user(Config),
    Member = login_user(Config),
    OwnerId = uid(Owner),
    MemberId = uid(Member),
    Workspace = seed_activation_workspace(OwnerId, MemberId),
    Wal = wal_eunit_support:install([OwnerId, MemberId]),
    RequestId = elib_id:gen("workspace_activation_recovery"),
    Body = #{<<"scope">> => <<"workspace">>, <<"workspace_id">> => Workspace,
        <<"member_uids">> => [uid_bin(Member)], <<"title">> => <<"recover activation">>,
        <<"request_id">> => RequestId},
    Worker = whereis(group_journal_activation),
    true = is_pid(Worker),
    try
        ok = sys:suspend(Worker),
        {Receipt, Group, Mid, Data} =
            try
                %% Client timeout may coincide with the coordinator call timeout:
                %% this is the expected lost-response seam, never a second create.
                Initial = try post(Config, Owner, ?ADD, Body) of
                    Response -> {response, Response}
                catch
                    error:{http_request_failed, {error, timeout}} -> response_timeout
                end,
                {ok, [#{<<"id">> := Gid}]} = elib_pg:query(
                    <<"SELECT id FROM \"group\" WHERE workspace_id=$1">>, [Workspace]),
                assert_creation_effects(Gid, Workspace, OwnerId, RequestId),
                case Initial of
                    {response, R} -> Gid = extract_gid(R);
                    response_timeout -> ok
                end,
                %% HTTP throttle remains live; recover_only is a read-only replay.
                timer:sleep(3100),
                R0 = post(Config, Owner, ?ADD, Body#{<<"recover_only">> => true}),
                Gid = extract_gid(R0),
                rest_assert:json_contains(
                    #{<<"payload">> => #{<<"creation_state">> => <<"replayed">>}}, R0),
                assert_creation_effects(Gid, Workspace, OwnerId, RequestId),
                timer:sleep(3100),
                R1 = post(Config, Owner, ?ADD, Body),
                Gid = extract_gid(R1),
                rest_assert:json_contains(
                    #{<<"payload">> => #{<<"creation_state">> => <<"replayed">>}}, R1),
                assert_creation_effects(Gid, Workspace, OwnerId, RequestId),
                {ok, [#{<<"group_id">> := Gid}]} = elib_pg:query(
                    <<"SELECT group_id FROM msg_journal_c2g_activation_intent WHERE group_id=$1">>,
                    [Gid]),
                {ok, []} = elib_pg:query(
                    <<"SELECT group_id FROM msg_journal_c2g_cutover WHERE group_id=$1">>, [Gid]),
                MsgId = elib_id:gen("ws_recovered_first_send"),
                true = byte_size(MsgId) =< 40,
                Frame = wal_eunit_support:c2g_data(OwnerId, Gid, <<"recover first message">>, Wal),
                wal_eunit_support:flush_acks(),
                {reply, _} = msg_c2g_logic:c2g(MsgId, OwnerId, Frame),
                receive
                    {journal_commit_ack, Ack} ->
                        error({ghost_commit_ack, Ack})
                after 100 -> ok
                end,
                {ok, [#{<<"count">> := 0}]} = elib_pg:query(
                    <<"SELECT count(*) AS count FROM (",
                      "SELECT msg_id FROM msg_c2g WHERE msg_id=$1 UNION ALL ",
                      "SELECT msg_id FROM msg_store_staging WHERE msg_id=$1 UNION ALL ",
                      "SELECT msg_id FROM msg_store WHERE msg_id=$1) rejected">>, [MsgId]),
                {R0, Gid, MsgId, Frame}
            after
                %% Restore the exact owned coordinator on every assertion/error.
                ok = sys:resume(Worker)
            end,
        ok = await_activation_drain(Group, 240),
        %% Retry the SAME unchanged message identity after real recovery.
        wal_eunit_support:flush_acks(),
        ok = msg_c2g_logic:c2g(Mid, OwnerId, Data),
        Seq = receive
            {journal_commit_ack, #{<<"type">> := <<"C2G_SERVER_ACK">>, <<"conv_seq">> := S} = Ack2} ->
                Mid = maps:get(<<"id">>, Ack2, maps:get(<<"in_reply_to">>, Ack2, undefined)), S
        after 5000 -> error(missing_recovered_commit_ack)
        end,
        true = Seq > 0,
        ok = wal_eunit_support:wait_c2g(Mid),
        {ok, [#{<<"conv_seq">> := Seq}]} = elib_pg:query(
            <<"SELECT conv_seq FROM msg_store WHERE msg_id=$1 AND group_id=$2">>, [Mid, Group]),
        {ok, [#{<<"conv_seq">> := Seq, <<"recipient_uids">> := Recipients}]} = elib_pg:query(
            <<"SELECT conv_seq,recipient_uids FROM msg_c2g_recipient_snapshot WHERE msg_id=$1">>,
            [Mid]),
        true = lists:member(MemberId, Recipients),
        {ok, [#{<<"count">> := 1}]} = elib_pg:query(
            <<"SELECT count(*) AS count FROM msg_c2g_timeline WHERE msg_id=$1 AND to_uid=$2">>,
            [Mid, MemberId]),
        assert_creation_effects(Group, Workspace, OwnerId, RequestId),
        verify(<<"GROUP-008">>, <<"POST">>, ?ADD, Body#{<<"recover_only">> => true}, Receipt,
            #{<<"http_status">> => 200, <<"code">> => 0}, fun common_assertions/1)
    after
        wal_eunit_support:cleanup(Wal)
    end.

assert_creation_effects(Group, Workspace, Owner, RequestId) ->
    {ok, [#{<<"id">> := Group}]} = elib_pg:query(
        <<"SELECT id FROM \"group\" WHERE workspace_id=$1">>, [Workspace]),
    {ok, [#{<<"count">> := 2}]} = elib_pg:query(
        <<"SELECT count(*) AS count FROM group_member WHERE group_id=$1 AND status=1">>,
        [Group]),
    {ok, [#{<<"resource_id">> := Group}]} = elib_pg:query(
        <<"SELECT resource_id FROM resource_create_receipt WHERE uid=$1 ",
          "AND operation='create_group' AND request_id=$2">>, [Owner, RequestId]),
    {ok, [#{<<"count">> := 1}]} = elib_pg:query(
        <<"SELECT count(DISTINCT msg_id) AS count FROM (",
          "SELECT msg_id FROM msg_store_staging WHERE from_id=$1 AND action='group_member_join' ",
          "AND payload->>'gid'=$2 UNION ALL ",
          "SELECT msg_id FROM msg_s2c WHERE from_id=$1 AND action='group_member_join' ",
          "AND payload->>'gid'=$2) effects">>, [Owner, integer_to_binary(Group)]),
    ok.

await_activation_drain(_Group, 0) -> error(workspace_activation_recovery_timeout);
await_activation_drain(Group, Attempts) ->
    case elib_pg:query(
        <<"SELECT group_id FROM msg_journal_c2g_activation_intent WHERE group_id=$1">>, [Group]
    ) of
        {ok, []} -> ok;
        {ok, [_]} -> timer:sleep(50), await_activation_drain(Group, Attempts - 1)
    end.

seed_activation_workspace(Owner, Member) ->
    Org = elib_tsid:generate(organization),
    Ws = elib_tsid:generate(workspace),
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO organization (id,name,owner_id) VALUES($1,'activation-org',$2)">>,
        [Org, Owner]),
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO organization_member(organization_id,user_id,status) VALUES($1,$2,'active')">>,
        [Org, Member]),
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO workspace(id,name,owner_id,organization_id,status,branding) ",
          "VALUES($1,'activation-ws',$2,$3,'active','{}'::jsonb)">>,
        [Ws, Owner, Org]),
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO workspace_member(workspace_id,user_id,status) ",
          "VALUES($1,$2,'active'),($1,$3,'active') ON CONFLICT DO NOTHING">>,
        [Ws, Owner, Member]),
    Ws.

assert_workspace_first_send(Group, Owner, Member, Outsider, Wal) ->
    Mid = elib_id:gen("ws_group_first_send"),
    true = byte_size(Mid) =< 40,
    Data = wal_eunit_support:c2g_data(Owner, Group, <<"first message">>, Wal),
    wal_eunit_support:flush_acks(),
    ok = msg_c2g_logic:c2g(Mid, Owner, Data),
    Seq = receive
        {journal_commit_ack, #{<<"type">> := <<"C2G_SERVER_ACK">>, <<"conv_seq">> := S} = Ack} ->
            Mid = maps:get(<<"id">>, Ack, maps:get(<<"in_reply_to">>, Ack, undefined)),
            S
    after 5000 -> error(missing_workspace_first_message_ack)
    end,
    true = Seq > 0,
    ok = wal_eunit_support:wait_c2g(Mid),
    {ok, [#{<<"conv_seq">> := Seq, <<"recipient_uids">> := Recipients}]} = elib_pg:query(
        <<"SELECT conv_seq,recipient_uids FROM msg_c2g_recipient_snapshot WHERE msg_id=$1">>,
        [Mid]),
    true = lists:member(Member, Recipients),
    false = lists:member(Outsider, Recipients),
    {ok, [#{<<"conv_seq">> := Seq}]} = elib_pg:query(
        <<"SELECT conv_seq FROM msg_store WHERE msg_id=$1 AND group_id=$2">>, [Mid, Group]),
    {ok, [#{<<"state">> := <<"published">>, <<"revision">> := 1, <<"tenant">> := Tenant}]} =
        elib_pg:query(
            <<"SELECT state,revision,tenant FROM msg_journal_c2g_parent_authority_intent ",
              "WHERE group_id=$1 AND revision=1">>, [Group]),
    {ok, []} = elib_pg:query(
        <<"SELECT group_id FROM msg_journal_c2g_activation_intent WHERE group_id=$1">>, [Group]),
    {ok, {ok, #{tenant := Tenant, cutover_epoch := Epoch}}, _} =
        msg_journal_route_lease:partition_cutover(
            msg_archive_repo:conv_key(<<"c2g">>, Owner, Group), 5000),
    {ok, {ok, true}, _} = msg_journal_route_group_read:parent_group_moderation_roles_ready(
        Tenant, Group, Epoch, workspace, 5000),
    Denied = elib_id:gen("workspace_outsider"),
    DeniedData = wal_eunit_support:c2g_data(Outsider, Group, <<"denied">>, Wal),
    {reply, _} = msg_c2g_logic:c2g(Denied, Outsider, DeniedData),
    {ok, [#{<<"count">> := 0}]} = elib_pg:query(
        <<"SELECT count(*) AS count FROM msg_c2g WHERE msg_id=$1">>, [Denied]),
    ok.

%% ===================================================================
%% Helpers
%% ===================================================================

login_user(Config) ->
    LoggedIn = rest_fixture:login(rest_fixture:create_user(#{}), rest_fixture:sign_key()),
    %% The JWT gate needs the asynchronously written user_device row.
    ok = rest_fixture:await_device_active(uid(LoggedIn), maps:get(did, LoggedIn)),
    LoggedIn.

uid(#{uid := Uid}) ->
    Uid.

uid_bin(#{uid := Uid}) ->
    integer_to_binary(Uid).

%% A gid that is guaranteed absent from the scratch database: a fresh
%% random bigint below 2^62 (stays inside the PG bigint range).
missing_gid() ->
    rand:uniform(4611686018427387903).

group_add(Config, Owner) ->
    post(Config, Owner, ?ADD, #{}).

group_detail(Config, User, Gid) ->
    get(Config, User, group_detail_path(Gid)).

group_detail_path(Gid) ->
    <<?DETAIL/binary, "?gid=", (integer_to_binary(Gid))/binary>>.

group_dissolve(Config, User, Gid) ->
    post(Config, User, ?DISSOLVE, #{<<"gid">> => Gid}).

group_join(Config, Inviter, Gid, Invitee) ->
    Body = #{<<"gid">> => Gid, <<"member_uids">> => [uid_bin(Invitee)]},
    post(Config, Inviter, ?JOIN, Body).

group_leave(Config, User, Gid) ->
    Body = #{<<"gid">> => Gid, <<"member_uids">> => [uid_bin(User)]},
    post(Config, User, ?LEAVE, Body).

member_page(Config, User, Gid) ->
    Path = <<?PAGE/binary, "?gid=", (integer_to_binary(Gid))/binary>>,
    get(Config, User, Path).

%% Journal leave commits on Ra and the PG projector is asynchronous; poll the
%% member page until the membership revocation becomes visible.
await_member_page_after_leave(Config, User, Gid, Attempts) ->
    Resp = member_page(Config, User, Gid),
    case {maps:get(body, Resp), Attempts} of
        {#{<<"code">> := 1}, _} ->
            Resp;
        {_, 0} ->
            Resp;
        {_, _} ->
            timer:sleep(50),
            await_member_page_after_leave(Config, User, Gid, Attempts - 1)
    end.

await_group_detail_after_dissolve(Config, User, Gid, Attempts) ->
    Resp = group_detail(Config, User, Gid),
    case {maps:get(body, Resp), Attempts} of
        {#{<<"code">> := 403}, _} ->
            Resp;
        {_, 0} ->
            Resp;
        {_, _} ->
            timer:sleep(50),
            await_group_detail_after_dissolve(Config, User, Gid, Attempts - 1)
    end.

post(Config, User, Path, Body) ->
    rest_client:post(?config(http_port, Config), Path, Body, headers(Config, User)).

get(Config, User, Path) ->
    rest_client:request(?config(http_port, Config), <<"GET">>, Path, <<>>, headers(Config, User)).

headers(_Config, User) ->
    Did = maps:get(did, User),
    maps:merge(
        rest_fixture:signed_headers(Did, rest_fixture:sign_key()),
        rest_fixture:auth_header(User)
    ).

verify(CaseId, Method, Path, Request, Response, Expected, AssertFun) ->
    Meta = #{
        case_id => CaseId,
        api => <<"api_v1_group">>,
        method => Method,
        path => Path,
        expected => Expected
    },
    rest_evidence:verify(Meta, Request, Response, AssertFun).

common_assertions(Response) ->
    rest_assert:status(200, Response),
    rest_assert:header_contains(<<"content-type">>, <<"application/json">>, Response),
    rest_assert:predicate([<<"sv_ts">>], fun is_integer/1, Response).

%% group/add answers #{group => #{id => Gid, owner_uid => OwnerUid, ...},
%% member_list => [owner, ...]} (group_logic:add/5 with personal scope).
assert_group_add(AddResp, Owner, Gid) ->
    common_assertions(AddResp),
    rest_assert:json_contains(
        #{
            <<"code">> => 0,
            <<"msg">> => <<"success.">>,
            <<"payload">> =>
                #{<<"group">> => #{<<"id">> => Gid, <<"owner_uid">> => uid(Owner)}}
        },
        AddResp
    ),
    rest_assert:predicate(
        [<<"payload">>, <<"member_list">>], fun(L) -> list_contains_user(L, uid(Owner)) end, AddResp
    ).

assert_group_detail(DetailResp, Gid, Owner) ->
    common_assertions(DetailResp),
    rest_assert:json_contains(
        #{
            <<"code">> => 0,
            <<"payload">> => #{<<"id">> => Gid, <<"owner_uid">> => uid(Owner)}
        },
        DetailResp
    ).

assert_member_join(JoinResp, Gid, Member) ->
    common_assertions(JoinResp),
    rest_assert:json_contains(
        #{<<"code">> => 0, <<"payload">> => #{<<"gid">> => Gid}}, JoinResp
    ),
    rest_assert:predicate(
        [<<"payload">>, <<"member_list">>],
        fun(L) -> list_contains_user(L, uid(Member)) end,
        JoinResp
    ).

extract_gid(AddResp) ->
    #{<<"code">> := 0, <<"payload">> := #{<<"group">> := #{<<"id">> := Gid}}} = maps:get(
        body, AddResp
    ),
    Gid.

list_contains_user(MemberList, Uid) when is_list(MemberList) ->
    lists:any(
        fun
            (M) when is_map(M) ->
                case maps:find(<<"user_id">>, M) of
                    {ok, Id} ->
                        ec_cnv:to_integer(Id) =:= Uid;
                    error ->
                        case maps:find(<<"id">>, M) of
                            {ok, Id2} -> ec_cnv:to_integer(Id2) =:= Uid;
                            error -> false
                        end
                end;
            (_) ->
                false
        end,
        MemberList
    );
list_contains_user(_, _) ->
    false.

%% Enforce the current fail-closed parent-resource contract. Check the exact
%% code, message and empty payload, not merely absence of returned group data.
assert_missing_group_denied(Response) ->
    rest_assert:json_contains(
        #{
            <<"code">> => 403,
            <<"msg">> => <<"无权限访问讨论区"/utf8>>
        },
        Response
    ),
    rest_assert:json_path([<<"payload">>], #{}, Response).
