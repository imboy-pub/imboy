%% e2e03_leg — E2E03 员工身份双模式腿（RUN01；锚点审计 §2 E2E03 修正锚）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真签）：
%%   INT-02 PUT /api/internal/v1/identity-mappings（幂等键 required；双域）→
%%     200 user_id 回读；
%%   INT-03 POST /api/internal/v1/identity-mappings/resolve →
%%     200 mappings（E3-1 新锚：registry 唯一真源）；
%%   负例族（E3-2 新锚）：同 ext 换绑他 user → resource_conflict；
%%     同 user 绑第二 ext → invalid_request；未映射 resolve → user_id null。
-module(e2e03_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 998301).
-define(OWNER, 998302).
%% 目标 Human A
-define(M1, 998311).
%% Human B（换绑冲突用）
-define(M2, 998312).
-define(SYS, 998303).
-define(SECRET, <<"e2e03_sys_key_secret_0123456789abcdef">>).
-define(EXT_ORG, <<"EXT-99830301">>).
-define(EXT_A, <<"EXT-99830311">>).
-define(EXT_B, <<"EXT-99830312">>).
base() ->
    case os:getenv("E2E_BASE") of
        false -> <<"http://127.0.0.1:9800">>;
        B -> list_to_binary(B)
    end.
-define(BIND_PATH, <<"/api/internal/v1/identity-mappings">>).
-define(RESOLVE_PATH, <<"/api/internal/v1/identity-mappings/resolve">>).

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
            enterprise_integration_ops:issue_key_tx(Conn, ?SYS, ?SECRET, undefined, null)
        end),
    Credential = maps:get(credential, Key),
    OrgHdr = #{<<"x-imboy-organization">> => ?EXT_ORG},
    IKey = fun(Tag) ->
        iolist_to_binary(
            io_lib:format("e2e03-ikey-~s-~b", [Tag, erlang:unique_integer([positive])])
        )
    end,
    %% 正例 1：INT-02 绑定 ext_A → M1
    BindBody = jsone:encode(#{
        <<"external_user_id">> => ?EXT_A,
        <<"user_id">> => ?M1
    }),
    BindHdr = e2e_http_driver:ibs_headers(
        Credential,
        <<"PUT">>,
        ?BIND_PATH,
        BindBody,
        OrgHdr#{<<"idempotency-key">> => IKey(<<"bind1">>)}
    ),
    {SBind, _HB, BBind} = e2e_http_driver:request(base(), <<"PUT">>, ?BIND_PATH, BindHdr, BindBody),
    BindEnv = jsone:decode(BBind),
    io:format("bind_status=~p body=~s~n", [SBind, binary:part(BBind, 0, min(200, byte_size(BBind)))]),
    %% 正例 2：INT-02 幂等重放（同 key 同 body → 存证快照重放）
    ReplayHdr = e2e_http_driver:ibs_headers(
        Credential,
        <<"PUT">>,
        ?BIND_PATH,
        BindBody,
        OrgHdr#{
            <<"idempotency-key">> =>
                maps:get(<<"idempotency-key">>, BindHdr)
        }
    ),
    {SReplay, _HR, _BReplay} =
        e2e_http_driver:request(base(), <<"PUT">>, ?BIND_PATH, ReplayHdr, BindBody),
    %% 正例 3：INT-03 resolve ext_A → user_id=M1
    ResBody = jsone:encode(#{<<"external_user_ids">> => [?EXT_A]}),
    ResHdr = e2e_http_driver:ibs_headers(
        Credential, <<"POST">>, ?RESOLVE_PATH, ResBody, OrgHdr
    ),
    {SRes, _HS, BRes} =
        e2e_http_driver:request(base(), <<"POST">>, ?RESOLVE_PATH, ResHdr, ResBody),
    ResEnv = jsone:decode(BRes),
    Mappings = maps:get(<<"mappings">>, ResEnv, []),
    %% 负例 1：同 ext_A 换绑 M2 → resource_conflict
    RebindBody = jsone:encode(#{
        <<"external_user_id">> => ?EXT_A,
        <<"user_id">> => ?M2
    }),
    RebindHdr = e2e_http_driver:ibs_headers(
        Credential,
        <<"PUT">>,
        ?BIND_PATH,
        RebindBody,
        OrgHdr#{<<"idempotency-key">> => IKey(<<"rebind">>)}
    ),
    {SRebind, _, BRebind} =
        e2e_http_driver:request(base(), <<"PUT">>, ?BIND_PATH, RebindHdr, RebindBody),
    %% 负例 2：M1 已绑 ext_A，再绑 ext_B → invalid_request
    DupUserBody = jsone:encode(#{
        <<"external_user_id">> => ?EXT_B,
        <<"user_id">> => ?M1
    }),
    DupUserHdr = e2e_http_driver:ibs_headers(
        Credential,
        <<"PUT">>,
        ?BIND_PATH,
        DupUserBody,
        OrgHdr#{<<"idempotency-key">> => IKey(<<"dupuser">>)}
    ),
    {SDupUser, _, BDupUser} =
        e2e_http_driver:request(base(), <<"PUT">>, ?BIND_PATH, DupUserHdr, DupUserBody),
    %% 负例 3：resolve 未映射 ext_C → user_id null（缺席判定）
    MissBody = jsone:encode(#{<<"external_user_ids">> => [<<"EXT-99830399">>]}),
    MissHdr = e2e_http_driver:ibs_headers(
        Credential, <<"POST">>, ?RESOLVE_PATH, MissBody, OrgHdr
    ),
    {SMiss, _, BMiss} =
        e2e_http_driver:request(base(), <<"POST">>, ?RESOLVE_PATH, MissHdr, MissBody),
    MissEnv = jsone:decode(BMiss),
    MissMappings = maps:get(<<"mappings">>, MissEnv, []),
    Code = fun(B) ->
        maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(B), #{}), undefined)
    end,
    Uid1 = fun(M) -> maps:get(<<"user_id">>, M, null) end,
    Assertions = [
        {bind_200_user_id, SBind =:= 200 andalso Uid1(BindEnv) =:= ?M1},
        {bind_idempotent_replay_200, SReplay =:= 200},
        {resolve_200_mapped,
            SRes =:= 200 andalso Mappings =/= [] andalso
                Uid1(hd(Mappings)) =:= ?M1},
        {rebind_conflict, SRebind =/= 200 andalso Code(BRebind) =:= <<"resource_conflict">>},
        {dup_user_invalid_request,
            SDupUser =/= 200 andalso
                Code(BDupUser) =:= <<"invalid_request">>},
        %% 未映射项合同=缺席（resolve 只返回命中项，不报错不返回——
        %% enterprise_identity_logic:resolve_mappings_tx moduledoc 口径）
        {resolve_unmapped_absent,
            SMiss =:= 200 andalso
                not lists:member(
                    <<"EXT-99830399">>,
                    [maps:get(<<"external_user_id">>, M, null) || M <- MissMappings]
                )},
        %% E3-2 DB oracle：三元组唯一（org,system,ext）恰一行
        {triple_unique_row, triple_count(Q) =:= 1}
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
            io:format("E2E03_LEG_OK~n", []),
            {ok, #{}};
        _ ->
            io:format("E2E03_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

triple_count(Q) ->
    case
        Q(
            <<
                "SELECT count(*)::int AS n FROM enterprise_external_identity "
                "WHERE organization_id=$1 AND integration_system_id=$2 AND external_user_id=$3"
            >>,
            [?ORG, ?SYS, ?EXT_A]
        )
    of
        {ok, [Row | _]} -> maps:get(<<"n">>, Row);
        _ -> -1
    end.

seed(Q) ->
    Exists = fun(Tb, Id) ->
        case Q(<<"SELECT 1 AS one FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
            {ok, [_ | _]} -> true;
            _ -> false
        end
    end,
    SeedUser = fun(Uid, Acc) ->
        case Exists(<<"\"user\"">>, Uid) of
            true ->
                ok;
            false ->
                Q(
                    <<
                        "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv,"
                        " account_type, status) VALUES ($1,'x',$2,'127.0.0.1','x',0,1)"
                    >>,
                    [Uid, Acc]
                ),
                ok
        end
    end,
    SeedUser(?OWNER, <<"t998_e2e03_owner">>),
    SeedUser(?M1, <<"t998_e2e03_m1">>),
    SeedUser(?M2, <<"t998_e2e03_m2">>),
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t998_e2e03_org',$2,'active',"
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
                    " updated_at) VALUES ($1,'e2e03-sys','e2e03-sys-display','active',1,"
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
            " VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, ?EXT_ORG, ?ORG, ?OWNER]
    ),
    %% 两名 active org member（classify_target 前置：user 须为 org 内 Human）
    lists:foreach(
        fun(Uid) ->
            case
                Q(
                    <<
                        "SELECT 1 AS one FROM organization_member "
                        "WHERE organization_id=$1 AND user_id=$2"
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
            end
        end,
        [?M1, ?M2]
    ),
    ok.
