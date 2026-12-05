%% e2e04_leg — E2E04 群准备腿（成员增删；RUN01 E2EINFRA③）。
%%
%% 锚点（G5PREP e2e-anchor-audit E4 段）：E4-1 = INT-04/05/06 域四面翻转
%% （BE15-c1）后 ibs_ 主链成员管理。腿：INT-04 建群（owner=首成员）→
%% INT-05 加已映射成员 → INT-06 移除 → member_count/群成员行随动断言。
-module(e2e04_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 996401).
-define(OWNER, 996811).
-define(SYS, 996402).
-define(H1, 996721).
-define(H2, 996722).
-define(BASE, <<"http://127.0.0.1:9800">>).

run_stack() ->
    Q = fun(Sql, Params) ->
        case elib_pg:query(Sql, Params) of
            {ok, Rows} -> {ok, Rows};
            {error, #error{code = <<"23505">>}} -> {ok, duplicate_skipped};
            {error, Reason} -> erlang:error({seed_failed, Reason, Sql})
        end
    end,
    seed(Q),
    {ok, Key} =
        elib_pg:with_tx(fun(Conn) ->
            enterprise_integration_ops:issue_key_tx(
                Conn,
                ?SYS,
                <<"e2e04_sys_key_secret_0123456789abcdef">>,
                undefined,
                null
            )
        end),
    Credential = maps:get(credential, Key),
    OrgHdr = #{<<"x-imboy-organization">> => <<"EXT-99074301">>},
    %% INT-04 建群（owner=首成员 EXT-99074401 → H1）
    B0 = jsone:encode(
        #{
            <<"workspace_id">> => 996802,
            <<"title">> => <<"e2e04-group">>,
            <<"members">> => [<<"EXT-99074401">>],
            <<"owner_external_user_id">> => <<"EXT-99074401">>
        }
    ),
    H0 = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        <<"/api/internal/v1/groups">>,
        B0,
        OrgHdr#{<<"idempotency-key">> => <<"e2e04-ikey-create">>}
    ),
    {S0, _H, B0R} =
        e2e_http_driver:request(?BASE, <<"POST">>, <<"/api/internal/v1/groups">>, H0, B0),
    io:format(
        "create_raw=~p body=~s~n",
        [S0, binary:part(B0R, 0, min(240, byte_size(B0R)))]
    ),
    Env0 = jsone:decode(B0R),
    Gid = maps:get(<<"group_id">>, Env0, 0),
    Path = iolist_to_binary(io_lib:format("/api/internal/v1/groups/~b/members", [Gid])),
    %% INT-05 加第二个已映射成员
    %% A0: handler 合同键=external_user_ids（members 为腿侧错键）
    BAdd = jsone:encode(#{<<"external_user_ids">> => [<<"EXT-99074402">>]}),
    HAdd = e2e_http_driver:ibs_headers(
        Credential, <<"PUT">>, Path, BAdd, OrgHdr#{
            <<"idempotency-key">> => (iolist_to_binary(
                io_lib:format("e2e04-ikey-add-~b", [erlang:unique_integer([positive])])
            ))
        }
    ),
    {SAdd, _HA, BRAdd} = e2e_http_driver:request(?BASE, <<"PUT">>, Path, HAdd, BAdd),
    io:format(
        "add_raw=~p body=~s~n",
        [SAdd, binary:part(BRAdd, 0, min(240, byte_size(BRAdd)))]
    ),
    EnvAdd = jsone:decode(BRAdd),
    %% INT-06 移除
    BDel = jsone:encode(#{<<"external_user_ids">> => [<<"EXT-99074402">>]}),
    HDel = e2e_http_driver:ibs_headers(
        Credential, <<"DELETE">>, Path, BDel, OrgHdr#{
            <<"idempotency-key">> => (iolist_to_binary(
                io_lib:format("e2e04-ikey-del-~b", [erlang:unique_integer([positive])])
            ))
        }
    ),
    {SDel, _HD, BRDel} = e2e_http_driver:request(?BASE, <<"DELETE">>, Path, HDel, BDel),
    io:format(
        "del_raw=~p body=~s~n",
        [SDel, binary:part(BRDel, 0, min(240, byte_size(BRDel)))]
    ),
    EnvDel = jsone:decode(BRDel),
    {ok, MRows} = Q(
        <<"SELECT count(*)::int AS n FROM group_member WHERE group_id=$1 AND status=1">>,
        [Gid]
    ),
    MemberRows = maps:get(<<"n">>, hd(MRows)),
    Assertions = [
        {create_200, S0 =:= 200},
        {add_200, SAdd =:= 200},
        {add_member_count, maps:get(<<"member_count">>, EnvAdd, 0) =:= 2},
        {del_200, SDel =:= 200},
        {del_removed_flag, maps:get(<<"removed">>, EnvDel, 0) >= 1},
        {final_member_rows, MemberRows =:= 1}
    ],
    Failed = [Id || {Id, false} <- Assertions],
    lists:foreach(
        fun({Id, Ok}) ->
            io:format("~s [~p]~n", [
                case Ok of
                    true -> "PASS";
                    false -> "FAIL"
                end,
                Id
            ])
        end,
        Assertions
    ),
    case Failed of
        [] ->
            io:format("E2E04_LEG_OK gid=~p rows=~p~n", [Gid, MemberRows]),
            {ok, #{gid => Gid}};
        _ ->
            io:format("E2E04_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

seed(Q) ->
    Exists =
        fun(Tb, Id) ->
            case Q(<<"SELECT 1 AS one FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
                {ok, [_ | _]} -> true;
                _ -> false
            end
        end,
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) "
                    "VALUES ($1,'x','t996_e2e04_owner','127.0.0.1','x')"
                >>,
                [?OWNER]
            ),
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t996_e2e04_org',$2,'active',"
                    "'{}'::jsonb,'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                >>,
                [?ORG, ?OWNER]
            ),
            ok
    end,
    case Exists(<<"enterprise_integration_system">>, ?SYS) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO enterprise_integration_system "
                    "(id, name, display_name, status, configuration_version, created_at,"
                    " updated_at) VALUES ($1,'e2e04-sys','e2e04-sys-display','active',1,"
                    "CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
                >>,
                [?SYS]
            ),
            ok
    end,
    Q(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled,"
            " authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ($1,'EXT-99074301',$2,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$3,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, ?ORG, ?OWNER]
    ),
    case Exists(<<"workspace">>, 996802) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO workspace (id, name, owner_id, status, type, branding,"
                    " created_at, updated_at, organization_id, version)"
                    " VALUES (996802,'e2e04-ws',$1,'active','enterprise','{}'::jsonb,"
                    " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP,$2,1)"
                >>,
                [?OWNER, ?ORG]
            ),
            ok
    end,
    lists:foreach(
        fun({Uid, Ext, Acc}) ->
            case Q(<<"SELECT 1 AS one FROM \"user\" WHERE id=$1">>, [Uid]) of
                {ok, [_ | _]} ->
                    ok;
                _ ->
                    Q(
                        <<
                            "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv)"
                            " VALUES ($1,'x',$2,'127.0.0.1','x')"
                        >>,
                        [Uid, Acc]
                    ),
                    ok
            end,
            case
                Q(
                    <<
                        "SELECT 1 AS one FROM organization_member WHERE organization_id=$1"
                        " AND user_id=$2"
                    >>,
                    [?ORG, Uid]
                )
            of
                {ok, [_ | _]} ->
                    ok;
                _ ->
                    Q(
                        <<
                            "INSERT INTO organization_member (organization_id, user_id, role,"
                            " invited_by, joined_at, status, created_at, updated_at)"
                            " VALUES ($1,$2,'member',$3,CURRENT_TIMESTAMP,'active',"
                            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                        >>,
                        [?ORG, Uid, ?OWNER]
                    ),
                    ok
            end,
            case
                Q(
                    <<
                        "SELECT 1 AS one FROM workspace_member WHERE workspace_id=996802"
                        " AND user_id=$1"
                    >>,
                    [Uid]
                )
            of
                {ok, [_ | _]} ->
                    ok;
                _ ->
                    Q(
                        <<
                            "INSERT INTO workspace_member (workspace_id, user_id, role,"
                            " invited_by, joined_at, status, created_at, updated_at)"
                            " VALUES (996802,$1,'member',$2,CURRENT_TIMESTAMP,'active',"
                            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                        >>,
                        [Uid, ?OWNER]
                    ),
                    ok
            end,
            case
                Q(
                    <<
                        "SELECT 1 AS one FROM enterprise_external_identity "
                        "WHERE organization_id=$1 AND integration_system_id=$2"
                        " AND external_user_id=$3"
                    >>,
                    [?ORG, ?SYS, Ext]
                )
            of
                {ok, [_ | _]} ->
                    ok;
                _ ->
                    Q(
                        <<
                            "INSERT INTO enterprise_external_identity "
                            "(id, organization_id, application_id, external_user_id,"
                            " user_id, status, created_at, updated_at,"
                            " integration_system_id)"
                            " VALUES ($1,$2,NULL,$3,$4,'active',CURRENT_TIMESTAMP,"
                            " CURRENT_TIMESTAMP,$5)"
                        >>,
                        [996730 + (Uid rem 100), ?ORG, Ext, Uid, ?SYS]
                    ),
                    ok
            end
        end,
        [
            {?H1, <<"EXT-99074401">>, <<"t996_e2e04_h1">>},
            {?H2, <<"EXT-99074402">>, <<"t996_e2e04_h2">>}
        ]
    ),
    ok.
