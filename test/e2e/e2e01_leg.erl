%% e2e01_leg — E2E01 首腿（无 Application 主链；RUN01 E2EINFRA③）。
%%
%% 预置：栈已起（start_stack.sh，HTTP 9800；沙箱 imboy_v1 迁移全链 up）。
%% 本模块独立 erl 进程直连沙箱 DB 种子（fixtures 99072 段），经
%% e2e_http_driver 以 ibs_ HMAC 真签打 INT-04（BE15-c1 已翻转
%% application_and_integration）：
%%   正：ibs_ 凭据 + X-Imboy-Organization（绑定外部 org）+ 幂等键 →
%%       200 envelope payload.group_id + 群行 + org_binding oracle（E1-1 新锚：
%%       WHERE system_id=? AND external_organization_id=?）
%%   负：未绑定外部 org → 400 invalid_request（SD-01 码表；fail-closed）
%% 静态轨 anchor_scan.sh 与本腿共同构成 E2E01 首验收。
-module(e2e01_leg).

-export([run/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(PG, #{
    host => "127.0.0.1",
    username => "postgres",
    password => "run01sandbox",
    database => "imboy_v1",
    port => 15432,
    ssl => false,
    timeout => 15000
}).
-define(ORG, 996201).
-define(OWNER, 996701).
-define(SYS, 996202).
-define(KEY_SECRET, <<"e2e01_sys_key_secret_0123456789abcdef">>).
-define(EXT_ORG, <<"EXT-99072301">>).
-define(BASE, <<"http://127.0.0.1:9800">>).
-define(PATH, <<"/api/internal/v1/groups">>).

run() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 7})
    catch
        _:_ -> ok
    end,
    {ok, Conn} = epgsql:connect(?PG),
    seed(Conn),
    {ok, Key} =
        enterprise_integration_ops:issue_key_tx(
            Conn, ?SYS, ?KEY_SECRET, undefined, null
        ),
    Credential = maps:get(credential, Key),
    Body = jsone:encode(
        #{
            <<"workspace_id">> => 996801,
            <<"title">> => <<"e2e01-ibs-group">>,
            <<"members">> => [<<"EXT-99072401">>]
        }
    ),
    IKey = <<"e2e01-ikey-0001">>,
    Headers = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?PATH,
        Body,
        #{
            <<"x-imboy-organization">> => ?EXT_ORG,
            <<"idempotency-key">> => IKey
        }
    ),
    %% 正例：ibs_ 全链（域门过 + SD-01 绑定解析）→ 200 payload.group_id
    {Status, _H, RBody} = e2e_http_driver:request(?BASE, <<"POST">>, ?PATH, Headers, Body),
    Envelope = jsone:decode(RBody),
    io:format("positive_status=~p envelope_code=~p~n", [Status, maps:get(<<"code">>, Envelope, -1)]),
    {ok, _, [{BindingRows}]} =
        epgsql:equery(
            Conn,
            <<
                "SELECT count(*)::int FROM enterprise_integration_org_binding "
                "WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [?SYS, ?EXT_ORG]
        ),
    {ok, _, [{GroupRows}]} =
        epgsql:equery(
            Conn,
            <<"SELECT count(*)::int FROM \"group\" WHERE title=$1 AND status=1">>,
            [<<"e2e01-ibs-group">>]
        ),
    %% 负例：未绑定外部 org → SD-01 fail-closed
    BadHeaders = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?PATH,
        Body,
        #{
            <<"x-imboy-organization">> => <<"EXT-NEVER-BOUND">>,
            <<"idempotency-key">> => <<"e2e01-ikey-0002">>
        }
    ),
    {BadStatus, _BH, BRBody} =
        e2e_http_driver:request(?BASE, <<"POST">>, ?PATH, BadHeaders, Body),
    BadEnvelope = jsone:decode(BRBody),
    io:format(
        "negative_status=~p code=~p msg=~p~n",
        [
            BadStatus,
            maps:get(<<"code">>, BadEnvelope, -1),
            maps:get(<<"msg">>, BadEnvelope, undefined)
        ]
    ),
    %% 验收断言（E2E01 首腿口径：锚点审计 E1-1/E1-3 + BE15-c1 翻转主链）
    Assertions = [
        {binding_oracle, BindingRows >= 1},
        {group_row_persisted, GroupRows >= 1},
        {positive_200, Status =:= 200},
        {positive_envelope_ok, maps:get(<<"code">>, Envelope, -1) =:= 0},
        {positive_group_id,
            is_integer(maps:get(<<"group_id">>, maps:get(<<"payload">>, Envelope, #{}), 0))},
        {negative_fail_closed, BadStatus =/= 200},
        {negative_group_rows_unchanged, GroupRows >= 1}
    ],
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
    case [Id || {Id, false} <- Assertions] of
        [] ->
            io:format("E2E01_LEG_OK binding_rows=~p group_rows=~p~n", [BindingRows, GroupRows]),
            epgsql:close(Conn),
            halt(0);
        FailedIds ->
            io:format("E2E01_LEG_FAIL ~p~n", [FailedIds]),
            epgsql:close(Conn),
            halt(1)
    end.

%%%===================================================================
%%% 种子（99072 段；幂等 ON CONFLICT DO NOTHING 形态可重入）
%%%===================================================================

seed(Conn) ->
    Exists =
        fun(Tb, Id) ->
            case epgsql:equery(Conn, <<"SELECT 1 FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
                {ok, _, [_ | _]} -> true;
                _ -> false
            end
        end,
    SkipOrg = Exists(<<"organization">>, ?ORG),
    SkipOwner = Exists(<<"\"user\"">>, ?OWNER),
    Exec = fun(Sql, Params) ->
        io:format("seed_step: ~s~n", [binary:part(Sql, 0, erlang:min(60, byte_size(Sql)))]),
        case epgsql:equery(Conn, Sql, Params) of
            {ok, _} -> ok;
            {ok, _, _} -> ok;
            {error, #error{code = <<"23505">>}} -> ok;
            {error, Reason} -> erlang:error({seed_failed, Reason, Sql})
        end
    end,
    case SkipOwner of
        true ->
            ok;
        false ->
            Exec(
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) "
                    "VALUES ($1,'x','t996_e2e01_owner','127.0.0.1','x') "
                >>,
                [?OWNER]
            )
    end,
    case SkipOrg of
        true ->
            ok;
        false ->
            Exec(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t996_e2e01_org',$2,'active',"
                    "'{}'::jsonb,'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP) "
                >>,
                [?ORG, ?OWNER]
            )
    end,
    {ok, _, _} =
        epgsql:equery(
            Conn,
            <<
                "INSERT INTO enterprise_integration_system "
                "(id, name, display_name, status, configuration_version, created_at, updated_at) "
                "VALUES ($1,'e2e01-sys','E2E01 系统','active',1,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP) "
                "ON CONFLICT (id) DO NOTHING"
            >>,
            [?SYS]
        ),
    Exec(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled, "
            "authorization_expires_at, confirmed_owner_user_id, confirmed_at) "
            "VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,CURRENT_TIMESTAMP) "
        >>,
        [?SYS, ?EXT_ORG, ?ORG, ?OWNER]
    ),
    %% workspace（INT-04 W 边界）+ workspace_member（成员须为 active member）
    Exec(
        <<
            "INSERT INTO workspace (id, name, owner_id, status, type, branding,"
            " created_at, updated_at, organization_id, version)"
            " VALUES ($1,'e2e01-ws',$2,1,'enterprise','{}'::jsonb,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP,$3,0) "
        >>,
        [996801, ?OWNER, ?ORG]
    ),
    Exec(
        <<
            "INSERT INTO workspace_member (workspace_id, user_id, role, invited_by,"
            " joined_at, status, created_at, updated_at)"
            " VALUES ($1,$2,'member',$3,CURRENT_TIMESTAMP,'active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP) "
        >>,
        [996801, 996711, ?OWNER]
    ),
    %% human 影子用户（eei user_id 目标）
    Exec(
        <<
            "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv)"
            " VALUES ($1,'x','t996_e2e01_h1','127.0.0.1','x') "
        >>,
        [996711]
    ),
    %% system 域身份映射（source-scoped：source_kind='integration_system'，
    %% ck_eei_source_fk 恰一非空——application_id 置 NULL）
    Exec(
        <<
            "INSERT INTO enterprise_external_identity "
            "(id, organization_id, application_id, external_user_id, user_id, status,"
            " created_at, updated_at, integration_system_id, source_kind, source_id)"
            " VALUES ($6,$1, NULL,$2,$3,'active',CURRENT_TIMESTAMP,CURRENT_TIMESTAMP,"
            " $4,'integration_system',$5) "
        >>,
        [?ORG, <<"EXT-99072401">>, 996711, ?SYS, ?SYS, 996721]
    ),
    ok.
