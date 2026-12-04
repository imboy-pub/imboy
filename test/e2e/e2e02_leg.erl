%% e2e02_leg — E2E02 ibs_ 主链腿 2（绑定拓扑矩阵 + 幂等重放；E2EINFRA③）。
%%
%% 锚点（G5PREP e2e-anchor-audit）：E2-1 = PK(system_id, external_organization_id)
%% + uq_eiob_system_org(system_id, organization_id) NULLS DISTINCT 双锚，
%% 禁旧单列 organization_id 唯一；E1-3 = INT-51 冻结路径转正。
%% 栈内执行（Q1 X-8 同路径）：正=同幂等键重放 INT-04（Idempotent-Replayed
%% 语义=同 group_id 快照）；矩阵=同 system 换 ext org 映射同内部 org →
%% uq_eiob_system_org 23505（拒绝）；同 system 同 ext org 重复 → PK 23505。
-module(e2e02_leg).

-include_lib("deps/epgsql/include/epgsql.hrl").

-export([run_stack/0]).

-define(ORG, 996201).
-define(OWNER, 996701).
-define(SYS, 996202).
-define(EXT_ORG, <<"EXT-99072301">>).
-define(BASE, <<"http://127.0.0.1:9800">>).
-define(PATH, <<"/api/internal/v1/groups">>).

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
                Conn, ?SYS, <<"e2e01_sys_key_secret_0123456789abcdef">>, undefined, null
            )
        end),
    Credential = maps:get(credential, Key),
    Body = jsone:encode(
        #{
            <<"workspace_id">> => 996801,
            <<"title">> => <<"e2e02-group">>,
            <<"members">> => [<<"EXT-99072401">>]
        }
    ),
    Headers = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?PATH,
        Body,
        #{<<"x-imboy-organization">> => ?EXT_ORG, <<"idempotency-key">> => <<"e2e02-ikey-1">>}
    ),
    {S1, _H1, B1} = e2e_http_driver:request(?BASE, <<"POST">>, ?PATH, Headers, Body),
    Env1 = jsone:decode(B1),
    Gid1 = maps:get(<<"group_id">>, Env1, 0),
    %% 幂等重放：同键同体 → 同 group_id（快照重放）。A0：重放须重签
    %% （nonce 单用=INT01 冻结合同，复用签名头会被 nonce 拒绝 401），
    %% Idempotency-Key 与 body 保持逐字一致=快照重放的判定输入。
    Headers2 = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?PATH,
        Body,
        #{<<"x-imboy-organization">> => ?EXT_ORG, <<"idempotency-key">> => <<"e2e02-ikey-1">>}
    ),
    {S2, _H2, B2} = e2e_http_driver:request(?BASE, <<"POST">>, ?PATH, Headers2, Body),
    Env2 = jsone:decode(B2),
    Gid2 = maps:get(<<"group_id">>, Env2, 0),
    %% 矩阵：同 system 换 ext org 映射同内部 org → uq_eiob_system_org 拒
    Q(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled,"
            " authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, <<"EXT-OTHER-ORG">>, ?ORG, ?OWNER]
    ),
    %% 同 system 换 ext org 映射同内部 org → uq_eiob_system_org 23505（Q 容忍）
    Q(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled,"
            " authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, <<"EXT-THIRD-ORG">>, ?ORG, ?OWNER]
    ),
    %% 同 (system, ext) 重复 → PK 23505（Q 容忍）
    Q(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled,"
            " authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, ?EXT_ORG, ?ORG, ?OWNER]
    ),
    {ok, CntRows} = Q(
        <<
            "SELECT external_organization_id, count(*)::int AS n "
            "FROM enterprise_integration_org_binding WHERE system_id=$1 "
            "GROUP BY external_organization_id"
        >>,
        [?SYS]
    ),
    Ns = [{maps:get(<<"external_organization_id">>, R), maps:get(<<"n">>, R)} || R <- CntRows],
    NOther = proplists:get_value(<<"EXT-THIRD-ORG">>, Ns, 0),
    NExt = proplists:get_value(?EXT_ORG, Ns, 0),
    Assertions = [
        {first_create_200, S1 =:= 200},
        {first_group_id, is_integer(Gid1) andalso Gid1 > 0},
        {replay_200, S2 =:= 200},
        {replay_same_group, Gid2 =:= Gid1},
        {matrix_unique_reject_other_ext_zero, NOther =:= 0},
        {dup_pk_still_one_row, NExt =:= 1}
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
            io:format("E2E02_LEG_OK gid=~p~n", [Gid1]),
            {ok, #{group_id => Gid1}};
        _ ->
            io:format("E2E02_LEG_FAIL ~p~n", [Failed]),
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
                    "VALUES ($1,'x','t996_e2e02_owner','127.0.0.1','x')"
                >>,
                [?OWNER]
            ),
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t996_e2e02_org',$2,'active',"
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
                    " updated_at) VALUES ($1,'e2e02-sys','e2e02-sys-display','active',1,"
                    "CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
                >>,
                [?SYS]
            ),
            ok
    end,
    ok.
