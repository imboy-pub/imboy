-module(resource_receipt_revocation_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-export([owned_case/2]).

%%%===================================================================
%%% @doc
%%% J25.a（channel-group-ux v2.2 §9）：已创建后撤权/删除资源分别——同键
%%% 重放或只查不返回无权内容、不复活、不重建、最小受理事实保留。
%%%
%%% 覆盖缺口（静态盘点 2026-11-01）：
%%%   - 删除向量（dissolve/delete_channel 同事务置位 resource_deleted →
%%%     unavailable）已由 group_creation_recovery_pg_tests 的
%%%     receipt_delete_and_expiry_window_test_ 与
%%%     channel_creation_recovery_tests 的 channel_receipt_delete_and_
%%%     expiry_test_ 覆盖（J24.b），本文件不重复；
%%%   - 撤权向量（plan §9.1 明确归属 J25.a 的缺口）此前无任何 case：
%%%     群侧 replay_decision/4 存活判定 status=1 且创建者仍是成员
%%%     （group_logic.erl group_receipt_resource_alive/2）；频道侧
%%%     replay_channel_decision/4 判定 status=1 且 creator_uid 仍为本
%%%     人（channel_logic_message.erl）。本文件以真实业务动作触发撤权：
%%%     群=真实 native Journal 租约转让后新群主移除原创建者（权威角色及代际投影，
%%%     再由新群主签发二维码恢复原创建者）；频道=创建者归档（archive_channel/2，
%%%     status 1→0，不置 resource_deleted）。
%%%
%%% 断言合同（§9 J25.a 行）：
%%%   1. 不返回无权内容：重放/只查结果为
%%%      {error, {create_resource_unavailable, ResourceId}}——元组仅含
%%%      核对用 ID，不含标题/成员/频道 DTO；
%%%   2. 不复活：成员行不回、对象不重建、status 不变；
%%%   3. 不重建：资源行数与 receipt 行数不变，错误 ≠ 首次创建；
%%%   4. 最小受理事实保留：resource_id/resource_deleted/request_digest
%%%      原值不动，撤权后同键不同载荷仍 request_id_conflict（事实绑定
%%%      优先于可用性判定）；
%%%   5. 撤权态是实时授权派生：真实恢复成员/归档恢复后重放回到
%%%      replayed——证明 receipt 从不"发放"授权，只回放既有事实。
%%%
%%% DB 不可用时按 TEST_WITH_DB 惯例 skip（PG-absent 运行不得计为通过）。
%%%===================================================================

-define(ORG_ID, fixture_id(organization)).
-define(WS_ID, fixture_id(workspace)).
-define(CREATOR_UID, fixture_id(creator)).
-define(MEMBER_UID, fixture_id(member)).
-define(MEMBER2_UID, fixture_id(member2)).
-define(MEMBER_UID_BIN, integer_to_binary(?MEMBER_UID)).
-define(MEMBER2_UID_BIN, integer_to_binary(?MEMBER2_UID)).

-define(G_REQ, <<"req-j25a-group">>).
-define(G_TITLE, <<"J25a撤权名"/utf8>>).
-define(G_TITLE_OTHER, <<"J25a另一名"/utf8>>).

-define(C_REQ, <<"req-j25a-channel">>).
-define(C_NAME, <<"J25a撤权频道"/utf8>>).
-define(C_NAME_OTHER, <<"J25a另一频道"/utf8>>).

%%%===================================================================
%%% 夹具（与 group_creation_recovery_pg_tests / channel_creation_recovery_tests
%%% 同构；UID 段独立避免串扰）
%%%===================================================================

%% The normal Journal authority deliberately forbids physical deletion of an
%% owned group's PG rows. Each case boots a fresh peer on its own marker DB;
%% the established marker helper is the only physical teardown.
with_owned_case(Case) ->
    State = inttest_marker_db:provision(#{
        env_prefix => <<"IMBOY_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    Role = <<"j25a_projection_", (binary:encode_hex(crypto:strong_rand_bytes(12), lowercase))/binary>>,
    Password = binary:encode_hex(crypto:strong_rand_bytes(24), lowercase),
    %% The default EUnit config deliberately has no deployment-specific role
    %% login. Provision only our unique restricted login, on the exact marker
    %% server, as the established REST test runner does for its own role.
    try create_owned_projector(State, Role, Password) of
        ok ->
            try
                ok = role_ddl(maps:get(maint_conn, State),
                    <<"GRANT imboy_journal_role_projector TO ", Role/binary>>),
                run_owned_case(Case, State, #{username => binary_to_list(Role),
                password => binary_to_list(Password)})
            after
                try
                    release_owned_db(State)
                after
                    drop_owned_projector(State, Role)
                end
            end
    catch
        Class:Reason:Stack ->
            %% CREATE did not succeed; never drop a possibly pre-existing role.
            release_owned_db(State),
            erlang:raise(Class, Reason, Stack)
    end.

create_owned_projector(#{maint_conn := Conn}, Role, Password) ->
    role_ddl(Conn, <<"CREATE ROLE ", Role/binary,
        " LOGIN INHERIT NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS PASSWORD '",
        Password/binary, "'">>).

role_ddl(Conn, Sql) ->
    %% Never include SQL or the password in an assertion/error payload.
    case epgsql:squery(Conn, Sql) of
        {ok, _, []} -> ok;
        {ok, _} -> ok;
        _ -> erlang:error(j25a_projector_role_ddl_failed)
    end.

drop_owned_projector(#{server := Server}, Role) ->
    {ok, Conn} = inttest_marker_db:safe_connect(
        inttest_marker_db:connect_opts(Server, maps:get(maint_db, Server))),
    try
        ok = role_ddl(Conn, <<"DROP ROLE ", Role/binary>>),
        {ok, _, [{false}]} = epgsql:equery(Conn,
            <<"SELECT EXISTS(SELECT 1 FROM pg_roles WHERE rolname=$1)">>, [Role]),
        ok
    after
        epgsql:close(Conn)
    end.

release_owned_db(State) ->
    inttest_marker_db:release(State),
    %% The marker release helper's warning-only failure is not a PASS here.
    {ok, [#{<<"remaining">> := 0}]} = elib_pg:query(
        <<"SELECT count(*)::int AS remaining FROM pg_database WHERE datname=$1">>,
        [maps:get(db, State)]),
    ok.

run_owned_case(Case, #{db := <<"inttest_", _/binary>> = Db} = State, RoleConf) ->
    Dir = filename:join(imboy_eunit_tmp:root(),
        "j25a-" ++ binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(12)))),
    ok = file:make_dir(Dir),
    ok = file:change_mode(Dir, 8#700),
    try
        Config = filename:join(Dir, "sys.config"),
        Tenant = <<"j25a-", (binary:encode_hex(crypto:strong_rand_bytes(12)))/binary>>,
        ok = write_owned_config(Config, Db, Tenant, State, RoleConf),
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Env = [
            {"IMBOY_TEST_CONFIG", Config}, {"TEST_HTTP_PORT", "0"}, {"HTTP_PORT", "0"},
            {"IMBOY_PG_DATABASE", binary_to_list(Db)}, {"IMBOY_PG_DB", binary_to_list(Db)},
            {"PGDATABASE", binary_to_list(Db)}
        ],
        Args = ["+S", "2", "+SDcpu", "1", "+SDio", "1", "-config", Config, "-pa" |
            lists:reverse(Paths)],
        {ok, Peer, _} = peer:start_link(#{connection => standard_io, args => Args, env => Env}),
        try
            ok = peer:call(Peer, ?MODULE, owned_case, [Case, Db], 150000)
        after
            peer:stop(Peer)
        end
    after
        ok = file:del_dir_r(Dir)
    end.

explicit_config_path() ->
    case os:getenv("IMBOY_TEST_CONFIG") of
        Path when is_list(Path), Path =/= [] -> filename:absname(Path);
        _ ->
            case init:get_argument(config) of
                {ok, [[Path]]} ->
                    Absolute = filename:absname(Path),
                    case filelib:is_regular(Absolute) of
                        true -> Absolute;
                        false -> Absolute ++ ".config"
                    end;
                _ -> filename:absname("config/sys.config")
            end
    end.

write_owned_config(Path, Db, Tenant, #{server := Server}, #{username := RoleUser} = RoleConf) ->
    {ok, [Config]} = file:consult(explicit_config_path()),
    {imboy, Imboy0} = lists:keyfind(imboy, 1, Config),
    %% The test-owned restricted login is independent of app/super logins.
    %% It is passed only through the 0700 directory / 0600 config file.
    Pg0 = proplists:get_value(pg_conf, Imboy0),
    #{start_mfa := {M, F, [PgConnection]}} = Pg0,
    true = unicode:characters_to_binary(maps:get(host, PgConnection)) =:=
        unicode:characters_to_binary(maps:get(host, Server)),
    true = maps:get(port, PgConnection) =:= maps:get(port, Server),
    true = maps:get(username, PgConnection) =/= RoleUser,
    Pg = Pg0#{start_mfa := {M, F, [PgConnection#{database => binary_to_list(Db)}]},
        max_count => 8, init_count => 1},
    Super0 = proplists:get_value(super_account, Imboy0),
    Super = Super0#{database => binary_to_list(Db)},
    Imboy = lists:foldl(fun({Key, Value}, Acc) -> lists:keystore(Key, 1, Acc, {Key, Value}) end,
        Imboy0, [{pg_conf, Pg}, {super_account, Super}, {journal_role_pg_conf, RoleConf},
            {journal_lease_tenant, {dedicated, Tenant}}, {start_mode, http}]),
    Owned = lists:keyreplace(imboy, 1, Config, {imboy, Imboy}),
    ok = file:write_file(Path, io_lib:format("~p.~n", [Owned]), [exclusive]),
    file:change_mode(Path, 8#600).

%% Actual DB, native identity/HMAC, Ra and restricted role-projector pool:
%% no meck, no manual activation or write through a legacy control fence.
owned_case(Case, Db) ->
    try
        {ok, Conn} = eunit_runner:eunit_setup_with_db(),
        try
            {ok, [#{<<"db">> := Db}]} =
                elib_pg:query(<<"SELECT current_database() AS db">>, []),
            true = imboy_pg_connection:role_projector_ready(),
            {ok, {dedicated, _}} = application:get_env(imboy, journal_lease_tenant),
            ok = new_fixture_ids(),
            ok = seed_test_rows(),
            case Case of
                group -> group_case();
                channel -> channel_case();
                roster -> roster_case()
            end
        after
            erase(j25a_ids),
            eunit_runner:eunit_cleanup_db(Conn)
        end
    after
        _ = application:stop(imboy),
        _ = application:stop(imboy_journal),
        ok = cleanup_owned_journal()
    end.

cleanup_owned_journal() ->
    %% eunit_runner owns a fresh per-VM absolute Journal path; a failure
    %% before it creates the directory does not authorize any other path.
    case application:get_env(imboy_journal, data_dir) of
        {ok, JournalDir} when is_list(JournalDir) ->
            case filename:dirname(JournalDir) =:= "/tmp" andalso
                lists:prefix("imboy-journal-eunit-" ++ os:getpid() ++ "-",
                    filename:basename(JournalDir)) andalso filelib:is_dir(JournalDir) of
                true ->
                    ok = file:del_dir_r(JournalDir),
                    {error, enoent} = file:read_link_info(JournalDir),
                    ok;
                false -> ok
            end;
        _ -> ok
    end.

new_fixture_ids() ->
    put(j25a_ids, #{organization => elib_tsid:generate(organization),
        workspace => elib_tsid:generate(workspace), creator => elib_tsid:generate(user),
        member => elib_tsid:generate(user), member2 => elib_tsid:generate(user)}),
    ok.

fixture_id(Name) -> maps:get(Name, get(j25a_ids)).

seed_test_rows() ->
    lists:foreach(
        fun({Sql, Params}) -> {ok, _} = elib_pg:execute(Sql, Params) end,
        [
            {
                <<"INSERT INTO \"user\" (id, account, nickname, password, reg_ip, reg_cosv) VALUES ",
                    "($1,'j25a-creator','j25a-creator','j25a-synthetic','127.0.0.1','j25a-synthetic'),",
                    "($2,'j25a-member','j25a-member','j25a-synthetic','127.0.0.1','j25a-synthetic'),",
                    "($3,'j25a-member2','j25a-member2','j25a-synthetic','127.0.0.1','j25a-synthetic')">>,
                [?CREATOR_UID, ?MEMBER_UID, ?MEMBER2_UID]
            },
            {<<"INSERT INTO organization (id, name, owner_id) VALUES ($1,'j25a-org',$2)">>, [
                ?ORG_ID, ?CREATOR_UID
            ]},
            %% MEMBER/MEMBER2 需 active organization_member（workspace 资源谓词）；
            %% owner 行由 trg_organization_owner_member_sync 自动同步。
            {<<"INSERT INTO organization_member (organization_id, user_id, status) VALUES ($1,$2,'active'),($1,$3,'active')">>,
                [?ORG_ID, ?MEMBER_UID, ?MEMBER2_UID]},
            {
                <<"INSERT INTO workspace (id, name, owner_id, organization_id, status, branding) ",
                    "VALUES ($1,'j25a-ws',$2,$3,'active','{}'::jsonb)">>,
                [?WS_ID, ?CREATOR_UID, ?ORG_ID]
            },
            {
                <<"INSERT INTO workspace_member (workspace_id, user_id, status) ",
                    "VALUES ($1,$2,'active'),($1,$3,'active'),($1,$4,'active')">>,
                [?WS_ID, ?CREATOR_UID, ?MEMBER_UID, ?MEMBER2_UID]
            }
        ]
    ).

receipt_row(Uid, Operation, RequestId) ->
    elib_pg:query(
        <<"SELECT resource_id, resource_deleted, request_digest, server_accepted_at ",
            "FROM resource_create_receipt ",
            "WHERE uid = $1 AND operation = $2 AND request_id = $3">>,
        [Uid, Operation, RequestId]
    ).

receipt_count(Uid, Operation) ->
    case
        elib_pg:query(
            <<"SELECT COUNT(*) AS cnt FROM resource_create_receipt ",
                "WHERE uid = $1 AND operation = $2">>,
            [Uid, Operation]
        )
    of
        {ok, [#{<<"cnt">> := Cnt}]} -> Cnt;
        Other -> error({receipt_count_failed, Other})
    end.

creator_is_member(Gid, Uid) ->
    {ok, [#{<<"active">> := Active}]} = elib_pg:query(
        <<"SELECT public.fn_msg_journal_c2g_current_member($1,$2) AS active">>, [Gid, Uid]),
    Active =:= group_member_ds:is_receipt_member(Gid, Uid)
        orelse error(receipt_membership_projection_mismatch),
    Active.

seed_native_device(Uid, Did) ->
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO public.user_device (id,user_id,device_id,device_type,status,created_at) ",
          "VALUES ($1,$2,$3,'ios',1,now())">>,
        [elib_tsid:generate(user_device), Uid, Did]),
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO public.user_auth_epoch(user_id,epoch,updated_at) VALUES ($1,1,now()) ",
          "ON CONFLICT (user_id) DO NOTHING">>, [Uid]),
    {ok, [#{<<"epoch">> := 1}]} = elib_pg:query(
        <<"SELECT epoch FROM public.user_auth_epoch WHERE user_id=$1">>, [Uid]),
    ok.

native_authorization(Uid) ->
    Did = <<"j25a-", (integer_to_binary(Uid))/binary>>,
    ok = seed_native_device(Uid, Did),
    Now = erlang:system_time(second),
    Key = config_ds:env(jwt_key, <<>>),
    true = is_binary(Key) andalso byte_size(Key) >= 32,
    Token = imboy_jwt:sign(#{<<"uid">> => Uid, <<"did">> => Did,
        <<"ep">> => 1, <<"sub">> => <<"tk">>, <<"iat">> => Now,
        <<"exp">> => Now + 300}, Key),
    Authorization = <<"Bearer ", Token/binary>>,
    {ok, #{current_uid := Uid, auth_did := Did} = Identity} =
        auth_ds:native_journal_identity(Authorization),
    {ok, Auth} = msg_journal_ws_session:authorize_http(Identity),
    {Authorization, Did, Auth}.

wait_projection(Fun) ->
    wait_projection(Fun, erlang:monotonic_time(millisecond) + 15000).

wait_projection(Fun, Deadline) ->
    case Fun() of
        true -> ok;
        false ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true -> timer:sleep(50), wait_projection(Fun, Deadline);
                false -> error(j25a_projection_timeout)
            end
    end.

role_state(Gid, Old, New) ->
    case elib_pg:query(
        <<"SELECT g.owner_uid AS owner,om.role AS old_role,nm.role AS new_role ",
          "FROM public.\"group\" g ",
          "JOIN public.group_member om ON om.group_id=g.id AND om.user_id=$2 ",
          "JOIN public.group_member nm ON nm.group_id=g.id AND nm.user_id=$3 WHERE g.id=$1">>,
        [Gid, Old, New]) of
        {ok, [#{<<"owner">> := New, <<"old_role">> := 1, <<"new_role">> := 4}]} -> true;
        {ok, [_]} -> false;
        Other -> error({role_probe_failed, Other})
    end.

group_count() ->
    {ok, [#{<<"cnt">> := Count}]} = elib_pg:query(
        <<"SELECT count(*) AS cnt FROM public.\"group\" WHERE workspace_id=$1">>, [?WS_ID]),
    Count.

%%%===================================================================
%%% BG：群撤权向量
%%%===================================================================

%% BG（J25.a）：创建受理 → 转让 → 新群主移除原创建者 → 同键重放/只查
%% 均 unavailable；不复活、不重建、最小事实保留、冲突绑定仍在。
group_receipt_revocation_replay_and_recover_only_test_() ->
    ?TEST_WITH_DB_TIMEOUT(240, fun() -> with_owned_case(group) end).

%% The owned peer and marker DB are genuinely isolated. Pause the actual
%% projector only long enough to see Journal retired while PG still has the
%% active group/member rows. Use real signed HTTP requests, then resume the
%% projector and independently require the exact tombstone and closed tenure.
group_roster_dissolution_authority_test_() ->
    ?TEST_WITH_DB_TIMEOUT(240, fun() -> with_owned_case(roster) end).

roster_case() ->
    Owner = ?CREATOR_UID, Member = ?MEMBER_UID, Other = ?MEMBER2_UID,
    {ok, Group} = group_logic:add(0, Owner, 1, [integer_to_binary(Member)]),
    {ok, Epoch} = group_member_logic:journal_group_epoch(Group),
    {ok, WorkspaceGroup} = group_logic:add(0, Owner, 1, [integer_to_binary(Other)],
        {<<"workspace">>, ?WS_ID}),
    {ok, _} = group_member_logic:journal_group_epoch(WorkspaceGroup),
    ok = application:set_env(imboy,api_auth_switch,<<"on">>),
    SignKey = rest_fixture:ensure_sign_key(),
    OwnerHeaders = roster_headers(Owner,SignKey),
    MemberHeaders = roster_headers(Member,SignKey),
    OtherHeaders = roster_headers(Other,SignKey),
    Port = ranch:get_port(imboy_listener),
    true = is_integer(Port) andalso Port > 0,
    roster_allowed(Port,Group,OwnerHeaders,[Owner,Member]),
    roster_allowed(Port,Group,MemberHeaders,[Owner,Member]),
    roster_allowed(Port,WorkspaceGroup,OtherHeaders,[Owner,Other]),
    roster_denied(Port,Group,OtherHeaders),
    roster_denied(Port,WorkspaceGroup,MemberHeaders),
    Notice = group_notice_retired_authority_tests:seed_notice(Group,Owner),
    WorkspaceNotice = group_notice_retired_authority_tests:seed_notice(WorkspaceGroup,Owner),
    NoticeBody = <<"retired-authority-body">>,
    group_notice_retired_authority_tests:allowed(Port,Group,Notice,OwnerHeaders,NoticeBody),
    group_notice_retired_authority_tests:allowed(Port,Group,Notice,MemberHeaders,NoticeBody),
    group_notice_retired_authority_tests:allowed(Port,WorkspaceGroup,WorkspaceNotice,OtherHeaders,NoticeBody),
    group_notice_retired_authority_tests:admin_allowed(Group,Owner),
    group_notice_retired_authority_tests:denied(Port,Group,Notice,OtherHeaders),
    group_notice_retired_authority_tests:admin_denied(Group,Notice,Other),
    group_notice_retired_authority_tests:admin_denied(Group,Notice,Member),
    group_notice_retired_authority_tests:denied(Port,WorkspaceGroup,WorkspaceNotice,MemberHeaders),
    Projector=whereis(msg_journal_projector),
    true=is_pid(Projector),
    Partition = <<"c2g:",(integer_to_binary(Group))/binary>>,
    try
        ok=sys:suspend(Projector,5000),
        {ok,{ok,{active,Epoch}},_}=msg_journal_route_lease:partition_owner(Partition,5000),
        ?assertMatch(#{<<"status">>:=1,<<"open_generations">>:=2,<<"event">>:=false},
            roster_dissolution_state(Group,Epoch)),
        #{status:=200,body:=#{<<"code">>:=0}}=rest_client:post(Port,<<"/api/v1/group/dissolve">>,
            #{<<"gid">>=>integer_to_binary(Group)},OwnerHeaders),
        {ok,{ok,{retired,Epoch}},_}=msg_journal_route_lease:partition_owner(Partition,5000),
        ?assertMatch(#{<<"status">>:=1,<<"open_generations">>:=2,<<"event">>:=false},
            roster_dissolution_state(Group,Epoch)),
        roster_denied(Port,Group,OwnerHeaders),
        roster_denied(Port,Group,MemberHeaders),
        group_notice_retired_authority_tests:denied(Port,Group,Notice,OwnerHeaders),
        group_notice_retired_authority_tests:denied(Port,Group,Notice,MemberHeaders),
        group_notice_retired_authority_tests:admin_denied(Group,Notice,Owner)
    after
        ok=sys:resume(Projector,5000)
    end,
    ok=wait_projection(fun() ->
        case roster_dissolution_state(Group,Epoch) of
            #{<<"status">>:=-1,<<"open_generations">>:=0,<<"event">>:=true}->true;
            #{<<"status">>:=1,<<"open_generations">>:=2,<<"event">>:=false}->false;
            Unexpected->error({inconsistent_roster_dissolution,Unexpected})
        end
    end),
    roster_denied(Port,Group,OwnerHeaders),
    roster_denied(Port,Group,MemberHeaders),
    roster_allowed(Port,WorkspaceGroup,OtherHeaders,[Owner,Other]),
    group_notice_retired_authority_tests:denied(Port,Group,Notice,OwnerHeaders),
    group_notice_retired_authority_tests:denied(Port,Group,Notice,MemberHeaders),
    group_notice_retired_authority_tests:admin_denied(Group,Notice,Owner),
    group_notice_retired_authority_tests:allowed(Port,WorkspaceGroup,WorkspaceNotice,OtherHeaders,NoticeBody).

roster_headers(Uid,SignKey) ->
    {Authorization,Did,_}=native_authorization(Uid),
    (rest_fixture:signed_headers(Did,SignKey))#{<<"authorization">>=>Authorization}.

roster_response(Port,Gid,Headers) ->
    Path = <<"/api/v1/group_member/page?gid=",(integer_to_binary(Gid))/binary>>,
    rest_client:request(Port,<<"GET">>,Path,<<>>,Headers).

roster_allowed(Port,Gid,Headers,Members) ->
    #{status:=200,body:=#{<<"code">>:=0,<<"payload">>:=#{<<"list">>:=Rows}}}=
        roster_response(Port,Gid,Headers),
    ?assertEqual(lists:sort(Members),lists:sort([elib_cnv:safe_to_integer(
        maps:get(<<"user_id">>,Row)) || Row<-Rows])).

roster_denied(Port,Gid,Headers) ->
    #{status:=200,body:=Body}=roster_response(Port,Gid,Headers),
    ?assertMatch(#{<<"code">>:=1,<<"msg">>:=<<"你不是群成员"/utf8>>},Body),
    ?assertEqual(#{},maps:get(<<"payload">>,Body,#{})).

roster_dissolution_state(Gid,Epoch) ->
    {ok,[State]}=elib_pg:query(
        <<"SELECT g.status,(SELECT count(*)::int FROM public.group_member_generation gg ",
          "WHERE gg.group_id=g.id AND gg.end_seq IS NULL) AS open_generations,",
          "EXISTS (SELECT 1 FROM public.msg_journal_c2g_dissolution d ",
          "WHERE d.group_id=g.id AND d.cutover_epoch=$2 AND d.partition_seq>0 ",
          "AND d.event_id<>'') AS event FROM public.\"group\" g ",
          "JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id ",
          "WHERE g.id=$1 AND c.cutover_epoch=$2">>,[Gid,Epoch]),
    State.

group_case() ->
    Payload = [?MEMBER_UID_BIN, ?MEMBER2_UID_BIN],
    {ok, Gid, accepted} = group_logic:add_with_receipt(
        0,
        ?CREATOR_UID,
        2,
        Payload,
        {<<"workspace">>, ?WS_ID},
        ?G_REQ,
        ?G_TITLE,
        false
    ),
    %% 基线：撤权前同键重放可得完整结果
    ?assertEqual(
        {ok, Gid, replayed},
        group_logic:add_with_receipt(
            0,
            ?CREATOR_UID,
            2,
            Payload,
            {<<"workspace">>, ?WS_ID},
            ?G_REQ,
            ?G_TITLE,
            false
        )
    ),
    {ok, [#{<<"request_digest">> := Digest0}]} = receipt_row(
        ?CREATOR_UID, <<"create_group">>, ?G_REQ
    ),

    %% 撤权动作（真实业务路径）：转让给初始成员 MEMBER2 →
    %% 创建者降为普通成员 → 新群主按角色矩阵移除创建者。
    {ok, Epoch} = group_member_logic:journal_group_epoch(Gid),
    Old = ?CREATOR_UID,
    New = ?MEMBER2_UID,
    {_, _, OldAuth} = native_authorization(Old),
    {NewAuthorization, NewDid, _} = native_authorization(New),
    {ok, #{<<"journal_event_id">> := _}} = group_member_logic:role_change_http(
        Gid, New, transfer, 1, <<"j25a-owner-transfer-01">>,
        #{journal_http_auth => OldAuth}),
    ok = wait_projection(fun() -> role_state(Gid, Old, New) end),
    {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
    {ok, {ok, active, 1}, _} = msg_journal_route_group_read:group_member_status(
        Gid, Tenant, Epoch, Old, 5000),
    {ok, {ok, active, 1}, _} = msg_journal_route_group_read:group_member_status(
        Gid, Tenant, Epoch, New, 5000),
    {ok, #{<<"journal_member_version">> := 2}} =
        group_member_removal_logic:remove([Old], Gid, New,
            #{authorization => NewAuthorization, did => NewDid,
              body => #{<<"journal_member_epoch">> => Epoch,
                  <<"journal_actor_version">> => 1, <<"journal_member_version">> => 1}},
            #{current_uid => New, current_did => NewDid, jwt_purpose => human}),
    ok = wait_projection(fun() -> msg_journal_c2g_cutover_repo:await_revocations(
        Gid, Epoch, [Old], 2) end),
    {ok, {ok, revoked, 2}, _} = msg_journal_route_group_read:group_member_status(
        Gid, Tenant, Epoch, Old, 5000),
    ?assertEqual(false, creator_is_member(Gid, Old)),

    %% 同键重放：撤权优先——不返回无权内容（仅核对 ID）、不复活
    %%（成员不回）、不重建（错误 ≠ 首次创建）。
    ?assertEqual(
        {error, {create_resource_unavailable, Gid}},
        group_logic:add_with_receipt(
            0,
            ?CREATOR_UID,
            2,
            Payload,
            {<<"workspace">>, ?WS_ID},
            ?G_REQ,
            ?G_TITLE,
            false
        )
    ),
    %% 只查同款：不新增占位/资源。
    ?assertEqual(
        {error, {create_resource_unavailable, Gid}},
        group_logic:add_with_receipt(
            0,
            ?CREATOR_UID,
            2,
            Payload,
            {<<"workspace">>, ?WS_ID},
            ?G_REQ,
            ?G_TITLE,
            true
        )
    ),
    ?assertEqual(false, creator_is_member(Gid, ?CREATOR_UID)),
    %% 不重建：资源与 receipt 各仍一行；对象存活（撤权 ≠ 删除）。
    ?assertEqual(1, receipt_count(?CREATOR_UID, <<"create_group">>)),
    ?assertEqual(1, group_count()),
    ?assertMatch(
        {ok, [#{<<"status">> := 1}]},
        elib_pg:query(<<"SELECT status FROM \"group\" WHERE id = $1">>, [Gid])
    ),
    %% 最小受理事实保留：resource_id/resource_deleted/digest 原值不动。
    ?assertMatch(
        {ok, [#{<<"resource_id">> := Gid, <<"resource_deleted">> := false}]},
        receipt_row(?CREATOR_UID, <<"create_group">>, ?G_REQ)
    ),
    {ok, [#{<<"request_digest">> := Digest1}]} = receipt_row(
        ?CREATOR_UID, <<"create_group">>, ?G_REQ
    ),
    ?assertEqual(Digest0, Digest1),
    %% 撤权后事实绑定优先：同键不同规范载荷仍 conflict（不因不可用
    %% 降级为首次创建或换键）。
    ?assertEqual(
        {error, request_id_conflict},
        group_logic:add_with_receipt(
            0,
            ?CREATOR_UID,
            2,
            Payload,
            {<<"workspace">>, ?WS_ID},
            ?G_REQ,
            ?G_TITLE_OTHER,
            false
        )
    ),

    %% A normal parent refresh deliberately excludes revoked membership. Use
    %% the same normal staging and recovery APIs as the scheduled product worker,
    %% on this isolated marker group only (no manual grant mutation/time change).
    {RefreshRevision, false} = refresh_parent_for_fixture(Gid, Epoch, Tenant, Old, false),
    {ok, {error, group_parent_denied}, _} = msg_journal_route_group_read:check_group_parent_authority(
        Tenant, Gid, Epoch, Old, 5000),
    {ok, {ok, RefreshRevision, 1}, _} = msg_journal_route_group_read:check_group_parent_authority(
        Tenant, Gid, Epoch, New, 5000),
    ?assertEqual(false, creator_is_member(Gid, Old)),

    %% 撤权态实时派生：新群主签发并核验真实二维码、Journal rejoin 后，
    %% 重放回到 replayed——receipt 从不发放授权，只回放
    %% 实时授权下的既有事实（"不复活"指回执不制造授权，非冻结对象）。
    {ok, #{<<"token">> := Invite}} = group_logic:issue_qrcode_invite(New, Gid),
    ?assertMatch({error,{403,_}},group_logic:redeem_qrcode_invite(Old,Gid,<<Invite/binary,"x">>)),
    ?assertEqual({RefreshRevision,false},parent_snapshot(Gid,Epoch,Tenant,Old)),
    {ok, journal_rejoined} = group_logic:redeem_qrcode_invite(Old, Gid, Invite),
    ok = wait_projection(fun() -> msg_journal_c2g_cutover_repo:await_rejoin(
        Gid, Epoch, Old, 3) end),
    {ok, {ok, active, 3}, _} = msg_journal_route_group_read:group_member_status(
        Gid, Tenant, Epoch, Old, 5000),
    ?assertEqual(true, creator_is_member(Gid, Old)),
    %% The original tenure remains denied by the legacy/history predicate;
    %% current receipt authority follows exact projected and live tenure 3.
    ?assertEqual(false, group_member_ds:is_member(Gid, Old)),
    ?assertEqual(true, group_member_ds:is_receipt_member(Gid, Old)),
    RejoinRevision=RefreshRevision+1,
    ?assertEqual({RejoinRevision,true},parent_snapshot(Gid,Epoch,Tenant,Old)),
    {ok,{ok,RejoinRevision,3},_}=msg_journal_route_group_read:check_group_parent_authority(
        Tenant,Gid,Epoch,Old,5000),
    {LaterRevision,true}=refresh_parent_for_fixture(Gid,Epoch,Tenant,Old,true),
    ?assertEqual(RejoinRevision+1,LaterRevision),
    {ok,journal_rejoined}=group_logic:redeem_qrcode_invite(Old,Gid,Invite),
    ?assertEqual({LaterRevision,true},parent_snapshot(Gid,Epoch,Tenant,Old)),
    {ok,{ok,active,3},_}=msg_journal_route_group_read:group_member_status(Gid,Tenant,Epoch,Old,5000),
    {ok,[#{<<"amount">>:=1}]}=elib_pg:query(
        <<"SELECT count(*)::int AS amount FROM public.msg_journal_c2g_member_rejoin WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3">>,
        [Gid,Epoch,Old]),
    ?assertEqual(
        {ok, Gid, replayed},
        group_logic:add_with_receipt(
            0,
            ?CREATOR_UID,
            2,
            Payload,
            {<<"workspace">>, ?WS_ID},
            ?G_REQ,
            ?G_TITLE,
            false
        )
    ),
    ?assertEqual(
        {ok, Gid, replayed},
        group_logic:add_with_receipt(0, ?CREATOR_UID, 2, Payload,
            {<<"workspace">>, ?WS_ID}, ?G_REQ, ?G_TITLE, true)
    ),
    ?assertEqual(1, receipt_count(?CREATOR_UID, <<"create_group">>)),
    ?assertEqual(1, group_count()),
    %% No physical deletion of owned rows: marker DB+Journal teardown owns all
    %% synthetic state without crossing the production fence.
    ok.

%% Force just the exact normal refresh transaction, without waiting for the
%% scheduled age threshold. Reads verify the committed ordinary snapshot.
refresh_parent_for_fixture(Gid,Epoch,Tenant,Uid,ExpectedContains) ->
    {Before,_}=parent_snapshot(Gid,Epoch,Tenant,Uid),
    Token = <<"workspace-refresh:",(binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
    Ttl=application:get_env(imboy,journal_lease_ttl_seconds,2040),
    %% Inspect the exact roster within the production staging transaction,
    %% after its reservation/group lock; return the unchanged production map.
    ReadGrants=fun(Conn,Group,GroupEpoch,TtlMs)->
        {ok,Grants}=group_parent_authority_intent_repo:workspace_grants_tx(
            Conn,Group,GroupEpoch,TtlMs),
        ?assertEqual(ExpectedContains,maps:is_key(Uid,Grants)),
        {ok,Grants}
    end,
    ok=elib_pg:with_tx(fun(Conn)->group_parent_authority_intent_repo:stage_parent_refresh_tx(
        Conn,Tenant,Gid,Epoch,Token,Ttl*1000,ReadGrants) end),
    {ok,Cursor,[]}=group_parent_authority_logic:recover_page(Gid-1,5000),
    true=Cursor=:=Gid orelse Cursor=:=0,
    {Revision,Contains}=parent_snapshot(Gid,Epoch,Tenant,Uid),
    ?assertEqual(ExpectedContains,Contains),
    ?assertEqual(Before+1,Revision),
    {ok,[#{<<"token">>:=Token}]}=elib_pg:query(
        <<"SELECT token FROM public.msg_journal_c2g_parent_authority_intent WHERE group_id=$1 AND cutover_epoch=$2 AND revision=$3 AND state='published'">>,
        [Gid,Epoch,Revision]),
    {Revision,Contains}.

%% Published snapshots deliberately clear grants in PG. Verify the exact
%% persisted revision and actual current Ra grant decision instead. A prior
%% normal refresh proved roster exclusion/inclusion before publication above.
parent_snapshot(Gid,Epoch,Tenant,Uid) ->
    {ok,[#{<<"revision">>:=Revision,<<"state">>:=<<"published">>,<<"grants_cleared">>:=true}]}=
        elib_pg:query(<<"SELECT revision,state,grants IS NULL AS grants_cleared ",
            "FROM public.msg_journal_c2g_parent_authority_intent WHERE group_id=$1 AND cutover_epoch=$2 ORDER BY revision DESC LIMIT 1">>,
            [Gid,Epoch]),
    case msg_journal_route_group_read:check_group_parent_authority(Tenant,Gid,Epoch,Uid,5000) of
        {ok,{ok,Revision,Version},_} when is_integer(Version),Version>0 -> {Revision,true};
        {ok,{error,group_parent_denied},_} -> {Revision,false};
        Other -> error({j25a_parent_snapshot_mismatch,Other})
    end.

%%%===================================================================
%%% BS：频道撤权向量
%%%===================================================================

%% BS（J25.a）：创建受理 → 创建者归档频道（status 1→0，不置
%% resource_deleted）→ 同键重放/只查均 unavailable；归档与删除语义分开
%%（归档保留受理事实、删除置位删除标识），恢复归档后重放回 replayed。
channel_receipt_revocation_replay_and_recover_only_test_() ->
    ?TEST_WITH_DB_TIMEOUT(240, fun() -> with_owned_case(channel) end).

channel_case() ->
    Opts = #{},
    {ok, Channel, accepted} = channel_logic:create_channel_with_receipt(
        ?CREATOR_UID, ?C_NAME, Opts, 20, {<<"personal">>, 0}, ?C_REQ, false
    ),
    Cid = maps:get(<<"id">>, Channel),
    %% 基线：撤权前重放可得完整 DTO
    ?assertMatch(
        {ok, #{<<"id">> := Cid}, replayed},
        channel_logic:create_channel_with_receipt(
            ?CREATOR_UID, ?C_NAME, Opts, 20, {<<"personal">>, 0}, ?C_REQ, false
        )
    ),
    {ok, [#{<<"request_digest">> := Digest0}]} = receipt_row(
        ?CREATOR_UID, <<"create_channel">>, ?C_REQ
    ),

    %% 撤权动作：创建者归档频道（频道无创建者转让——status 变更即
    %% 创建者回执不可用态；archive 与 delete 是两条不同代码路径，
    %% 本断言同时钉住两者不混淆）。
    {ok, _} = channel_logic:archive_channel(?CREATOR_UID, integer_to_binary(Cid)),
    ?assertMatch(
        {ok, [#{<<"status">> := 0}]},
        elib_pg:query(<<"SELECT status FROM channel WHERE id = $1">>, [Cid])
    ),
    ?assertMatch(
        {ok, [#{<<"resource_deleted">> := false}]},
        receipt_row(?CREATOR_UID, <<"create_channel">>, ?C_REQ)
    ),

    %% 同键重放/只查：不返回无权内容、不复活、不重建。
    ?assertEqual(
        {error, {create_resource_unavailable, Cid}},
        channel_logic:create_channel_with_receipt(
            ?CREATOR_UID, ?C_NAME, Opts, 20, {<<"personal">>, 0}, ?C_REQ, false
        )
    ),
    ?assertEqual(
        {error, {create_resource_unavailable, Cid}},
        channel_logic:create_channel_with_receipt(
            ?CREATOR_UID, ?C_NAME, Opts, 20, {<<"personal">>, 0}, ?C_REQ, true
        )
    ),
    ?assertEqual(1, receipt_count(?CREATOR_UID, <<"create_channel">>)),
    %% 最小受理事实保留：resource_id/resource_deleted/digest 原值。
    ?assertMatch(
        {ok, [#{<<"resource_id">> := Cid, <<"resource_deleted">> := false}]},
        receipt_row(?CREATOR_UID, <<"create_channel">>, ?C_REQ)
    ),
    {ok, [#{<<"request_digest">> := Digest1}]} = receipt_row(
        ?CREATOR_UID, <<"create_channel">>, ?C_REQ
    ),
    ?assertEqual(Digest0, Digest1),
    %% 撤权后冲突绑定仍在。
    ?assertEqual(
        {error, request_id_conflict},
        channel_logic:create_channel_with_receipt(
            ?CREATOR_UID, ?C_NAME_OTHER, Opts, 20, {<<"personal">>, 0}, ?C_REQ, false
        )
    ),

    %% 撤权态实时派生：业务恢复归档（restore_channel）后重放回
    %% replayed，同 ID 零新资源。
    {ok, _} = channel_logic:restore_channel(?CREATOR_UID, integer_to_binary(Cid)),
    {ok, Channel2, replayed} = channel_logic:create_channel_with_receipt(
        ?CREATOR_UID, ?C_NAME, Opts, 20, {<<"personal">>, 0}, ?C_REQ, false
    ),
    ?assertEqual(Cid, maps:get(<<"id">>, Channel2)),
    ?assertEqual(1, receipt_count(?CREATOR_UID, <<"create_channel">>)),
    ok.
