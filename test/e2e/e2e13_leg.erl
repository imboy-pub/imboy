%% e2e13_leg — E2E13 Owner claim/bootstrap 腿（RUN01 W2；G5PREP audit §3 草案 +
%% Q1 余腿判据清单 §E2E13；BE17-P1 接线修复后可跑）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真签；段位 99042xxx）：
%%   ACC-8.1.8 正例：ibs_ 凭证经 INT-43 POST /api/internal/v1/directory/sync
%%     （org_policy=bootstrap；header ext == body external_id 逐字节）对全新
%%     external org 首同步 → 2xx；DB oracle：organization 新行 owner_id IS NULL
%%     + owner_claim_status='pending_claim' + binding enabled=t + 零 Owner
%%     注册/零 GI-10 确认（全程被测产出）；
%%   幂等：同 external_org 二次同步（新 Idempotency-Key）→ 2xx 不重复建企；
%%   ACC-8.1.11 负例（N3）：bootstrap 载荷携带 Owner 字段
%%     （owner_external_user_id）→ 显式拒绝码 + 新 org owner_id 恒 NULL；
%%   GI-24 认领正例腿（治理面 JWT）随 admin lane 载体（D-INT04-1 修复后
%%   AD08 联验），本腿不写；N1 同名/N2 同 ext 三连负例语义核对挂 BE17SBX
%%   交叉（audit §3.3），下一窗补全——如实登记不伪装。
-module(e2e13_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

%% ACC-8.1.11 背景：已有 Owner 企
-define(OWNED_ORG, 99042001).
-define(OWNED_OWNER, 99042002).
-define(SYS, 99042003).
-define(SECRET, <<"e2e13_sys_key_secret_0123456789abcdef">>).
%% 全新 external org（bootstrap 正例）
-define(EXT_NEW, <<"EXT-99042201">>).
%% owner 字段携带负例用（全新未绑）
-define(EXT_NEW2, <<"EXT-99042202">>).
%% O-9 N1 同名腿用（全新未绑；bootstrap 名与背景企相同→D-5 新独立企）
-define(EXT_SAME_NAME, <<"EXT-99042203">>).
%% 背景企的既有绑定 ext
-define(EXT_OWNED, <<"EXT-99042099">>).
-define(BASE_DIR_SYNC, <<"/api/internal/v1/directory/sync">>).

base() ->
    case os:getenv("E2E_BASE") of
        false -> <<"http://127.0.0.1:9800">>;
        B -> list_to_binary(B)
    end.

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
    %% 正例：全新 ext org bootstrap 首同步（header ext == body external_id）
    PosBody = sync_body(?EXT_NEW, <<"e2e13-bootstrap-org">>, []),
    PosHdr = hdr(Credential, PosBody, ?EXT_NEW, <<"e2e13-ikey-pos-0001">>),
    {SPos, _HP, BPos} = post(PosHdr, PosBody),
    io:format(
        "bootstrap_status=~p raw=~s~n",
        [SPos, binary:part(BPos, 0, min(200, byte_size(BPos)))]
    ),
    %% DB oracle #1（ACC-8.1.8）：org 产物三断言
    {ok, OrgRows} = Q(
        <<
            "SELECT o.owner_id, o.owner_claim_status, b.enabled "
            "FROM organization o "
            "JOIN enterprise_integration_org_binding b "
            "  ON b.organization_id=o.id AND b.system_id=$2 "
            "WHERE b.external_organization_id=$1"
        >>,
        [?EXT_NEW, ?SYS]
    ),
    {OwnerId, ClaimStatus, Enabled} =
        case OrgRows of
            [Row | _] ->
                {
                    maps:get(<<"owner_id">>, Row),
                    maps:get(<<"owner_claim_status">>, Row),
                    maps:get(<<"enabled">>, Row)
                };
            [] ->
                {missing, missing, missing}
        end,
    io:format(
        "bootstrap_oracle owner_id=~p claim=~p enabled=~p~n",
        [OwnerId, ClaimStatus, Enabled]
    ),
    {ok, AuditRows} = Q(
        <<
            "SELECT count(*)::int AS n FROM enterprise_audit_event "
            "WHERE action='directory.integration_bootstrapped' AND resource_type="
            "'directory_sync' AND created_at > (CURRENT_TIMESTAMP - "
            "INTERVAL '10 minutes')"
        >>,
        []
    ),
    AuditN = maps:get(<<"n">>, hd(AuditRows)),
    %% A0：断言对象改用 same_name bootstrap（本轮新 ext 首次同步=确定写
    %% 审计行；EXT_NEW 跨轮幂等分支不重复写，10 分钟窗口会漏上轮行）
    {ok, SameNameAuditRows} = Q(
        <<
            "SELECT count(*)::int AS n FROM enterprise_audit_event "
            "WHERE action='directory.integration_bootstrapped' AND resource_type="
            "'directory_sync' AND created_at > (CURRENT_TIMESTAMP - "
            "INTERVAL '10 minutes') AND detail::text LIKE '%EXT-99042203%'"
        >>,
        []
    ),
    SameNameAuditN = maps:get(<<"n">>, hd(SameNameAuditRows)),
    %% 幂等：同 external_org 二次同步（新 key）→ 2xx 不重复建企
    PosBody2 = sync_body(?EXT_NEW, <<"e2e13-bootstrap-org">>, []),
    PosHdr2 = hdr(Credential, PosBody2, ?EXT_NEW, <<"e2e13-ikey-pos-0002">>),
    {SResync, _, BResync} = post(PosHdr2, PosBody2),
    io:format(
        "resync_status=~p raw=~s~n",
        [SResync, binary:part(BResync, 0, min(120, byte_size(BResync)))]
    ),
    {ok, OrgCntRows} = Q(
        <<
            "SELECT count(*)::int AS n FROM organization o "
            "JOIN enterprise_integration_org_binding b "
            "  ON b.organization_id=o.id "
            "WHERE b.system_id=$1 AND b.external_organization_id=$2"
        >>,
        [?SYS, ?EXT_NEW]
    ),
    OrgCnt = maps:get(<<"n">>, hd(OrgCntRows)),
    %% ACC-8.1.11 N3：对已有 Owner 企（绑定 ext）的同步载荷携带 Owner 字段
    %% ——防抢占（ADR-000-13 §4）：换 owner 尝试显式拒绝，org 零变化
    OwnerBody = sync_body(
        ?EXT_OWNED,
        <<"t99042_e2e13_owned_org">>,
        [
            #{
                <<"external_user_id">> => <<"EXT-99042399">>,
                <<"display_name">> => <<"e2e13-would-be-owner">>,
                <<"source_status">> => <<"active">>,
                <<"source_version">> => 1,
                <<"membership">> =>
                    #{
                        <<"version">> => 1,
                        <<"status">> => <<"active">>,
                        <<"department_external_ids">> => []
                    }
            }
        ]
    ),
    OwnerOrgSpec = #{
        <<"external_id">> => ?EXT_OWNED,
        <<"name">> => <<"t99042_e2e13_owned_org">>,
        <<"version">> => 1,
        <<"owner_external_user_id">> => <<"EXT-99042399">>
    },
    OwnerBody2 = jsone:encode(
        maps:put(<<"organization">>, OwnerOrgSpec, jsone:decode(OwnerBody))
    ),
    OwnerHdr = hdr(Credential, OwnerBody2, ?EXT_OWNED, <<"e2e13-ikey-own-0001">>),
    {SOwner, _, BOwner} = post(OwnerHdr, OwnerBody2),
    OwnerEnv = jsone:decode(BOwner),
    OwnerCode =
        maps:get(<<"code">>, maps:get(<<"error">>, OwnerEnv, #{}), undefined),
    io:format("owner_field_status=~p code=~p~n", [SOwner, OwnerCode]),
    %% 零变化 oracle：负例 ext 不得产生 org/binding；背景企 owner 不变
    {ok, NegOrgRows} = Q(
        <<
            "SELECT count(*)::int AS n FROM organization o "
            "JOIN enterprise_integration_org_binding b "
            "  ON b.organization_id=o.id "
            "WHERE b.system_id=$1 AND b.external_organization_id=$2"
        >>,
        [?SYS, ?EXT_OWNED]
    ),
    NegOrgCnt = maps:get(<<"n">>, hd(NegOrgRows)),
    {ok, OwnedRows} = Q(
        <<"SELECT owner_id, owner_claim_status FROM organization WHERE id=$1">>,
        [?OWNED_ORG]
    ),
    OwnedOwner = maps:get(<<"owner_id">>, hd(OwnedRows)),
    OwnedClaim = maps:get(<<"owner_claim_status">>, hd(OwnedRows)),
    Code = fun(B) ->
        maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(B), #{}), undefined)
    end,
    %% O-9 N1 同名腿（BE17SBX D-5 先例）：与背景企同名的新 ext bootstrap
    %% → 新独立组织创建（不报错/不改写/不合并既有企）
    SameNameBody = sync_body(?EXT_SAME_NAME, <<"t99042_e2e13_owned_org">>, []),
    SameNameHdr = hdr(Credential, SameNameBody, ?EXT_SAME_NAME, <<"e2e13-ikey-samename-0001">>),
    {SSame, _, BSame} = post(SameNameHdr, SameNameBody),
    io:format(
        "same_name_status=~p raw=~s~n",
        [SSame, binary:part(BSame, 0, min(160, byte_size(BSame)))]
    ),
    {ok, SameNameRows} = Q(
        <<"SELECT count(*)::int AS n FROM organization WHERE name='t99042_e2e13_owned_org'">>,
        []
    ),
    SameNameOrgN = maps:get(<<"n">>, hd(SameNameRows)),
    {ok, OwnedAfterRows} = Q(
        <<"SELECT owner_id, owner_claim_status FROM organization WHERE id=$1">>,
        [?OWNED_ORG]
    ),
    {OwnedOwner2, OwnedClaim2} =
        case OwnedAfterRows of
            [R2 | _] ->
                {maps:get(<<"owner_id">>, R2), maps:get(<<"owner_claim_status">>, R2)};
            [] ->
                {missing, missing}
        end,
    Assertions = [
        {bootstrap_2xx, SPos =:= 200 orelse SPos =:= 201},
        {org_owner_null, OwnerId =:= null},
        {org_pending_claim, ClaimStatus =:= <<"pending_claim">>},
        {binding_enabled, Enabled =:= true},
        {bootstrap_audit_row, SameNameAuditN >= 1},
        {resync_2xx, SResync =:= 200 orelse SResync =:= 201},
        {no_duplicate_org, OrgCnt =:= 1},
        {owner_field_rejected, SOwner =/= 200 andalso SOwner =/= 201},
        {owner_field_explicit_code, OwnerCode =:= <<"organization_boundary_violation">>},
        {owned_binding_still_one_row, NegOrgCnt =:= 1},
        {owned_org_owner_unchanged, OwnedOwner =:= ?OWNED_OWNER},
        {owned_org_claimed, OwnedClaim =:= <<"claimed">>},
        %% O-9 N1 同名腿（D-5：同名→新独立企，背景企零变化）
        {same_name_new_org_created, SSame =:= 200 andalso SameNameOrgN >= 2},
        {same_name_owned_org_unchanged,
            OwnedOwner2 =:= ?OWNED_OWNER andalso OwnedClaim2 =:= <<"claimed">>},
        {pos_response_no_owner_leak, Code(BPos) =:= undefined}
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
            io:format("E2E13_LEG_OK owner_field_code=~p~n", [OwnerCode]),
            {ok, #{owner_field_code => OwnerCode}};
        _ ->
            io:format("E2E13_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

%% INT-43 载荷（validate/1 合同：恰三键 organization/departments/persons；
%% org spec 恰 external_id/name/version[/owner_external_user_id]）
sync_body(ExtId, Name, Persons) ->
    jsone:encode(
        #{
            <<"organization">> =>
                #{<<"external_id">> => ExtId, <<"name">> => Name, <<"version">> => 1},
            <<"departments">> => [],
            <<"persons">> => Persons
        }
    ).

hdr(Credential, Body, ExtOrg, IKey) ->
    e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?BASE_DIR_SYNC,
        Body,
        #{<<"x-imboy-organization">> => ExtOrg, <<"idempotency-key">> => IKey}
    ).

post(Headers, Body) ->
    e2e_http_driver:request(base(), <<"POST">>, ?BASE_DIR_SYNC, Headers, Body).

seed(Q) ->
    Exists = fun(Tb, Id) ->
        case Q(<<"SELECT 1 AS one FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
            {ok, [_ | _]} -> true;
            _ -> false
        end
    end,
    case Exists(<<"\"user\"">>, ?OWNED_OWNER) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv)"
                    " VALUES ($1,'x','t99042_e2e13_owner','127.0.0.1','x')"
                >>,
                [?OWNED_OWNER]
            ),
            ok
    end,
    case Exists(<<"organization">>, ?OWNED_ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " owner_claim_status, created_at, updated_at)"
                    " VALUES ($1,'t99042_e2e13_owned_org',$2,'active','{}'::jsonb,"
                    "'{}'::jsonb,'claimed',CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
                >>,
                [?OWNED_ORG, ?OWNED_OWNER]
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
                    " updated_at) VALUES ($1,'e2e13-sys','e2e13-sys-display','active',1,"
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
        [?SYS, ?EXT_OWNED, ?OWNED_ORG, ?OWNED_OWNER]
    ),
    ok.
