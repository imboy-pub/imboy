%% e2e06_leg — E2E06 自动通知被拒腿（RUN01；锚点审计 §2 E2E06 修正锚 + BE14 门）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真签）：
%%   INT-56 POST /api/internal/v1/conversations/:id/notifications
%%     （E6-2 新锚：409 档 cs_session_required 已冻结）对存在 conversation
%%     但无开放 CS 会话的（org,conversation）发起 → 409 cs_session_required；
%%   五表零插入 Oracle（锚点审计 E6-4：webhook 事件行锚改 bot_delivery）：
%%     customer_service_session / enterprise_contact / enterprise_conversation /
%%     message / bot_delivery 全零增量（门=同事务首条只读 SELECT，拒绝路径
%%     天然零写——O-01 零 failed 事件 + O-10 零审计一并由计数承载）。
-module(e2e06_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 9903601).
-define(OWNER, 9903602).
-define(SYS, 9903603).
-define(SECRET, <<"e2e06_sys_key_secret_0123456789abcdef">>).
-define(EXT_ORG, <<"EXT-99036901">>).
-define(WS, 99036301).
-define(CONTACT, 99036201).
-define(CONV, 99036101).
base() ->
    case os:getenv("E2E_BASE") of
        false -> <<"http://127.0.0.1:9800">>;
        B -> list_to_binary(B)
    end.
-define(NOTIF_PATH,
    <<"/api/internal/v1/conversations/99036101/notifications">>
).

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
    %% 五表 Before 计数（scoped：三 CS 表按 org；message/bot_delivery 全表
    %% ——沙箱单租户串行跑腿，全表计数即零增量口径）
    Before = counts(Q),
    %% 负例：无开放会话 → 409 cs_session_required（E6-2 冻结档）
    Body = jsone:encode(#{
        <<"title">> => <<"e2e06-auto-notification">>,
        <<"content">> => <<"system pushed notification without open cs session">>
    }),
    Headers = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?NOTIF_PATH,
        Body,
        OrgHdr#{<<"idempotency-key">> => <<"e2e06-ikey-reject-0001">>}
    ),
    {Status, _H, RBody} =
        e2e_http_driver:request(base(), <<"POST">>, ?NOTIF_PATH, Headers, Body),
    Env = jsone:decode(RBody),
    Code = maps:get(<<"code">>, maps:get(<<"error">>, Env, #{}), undefined),
    io:format("reject_status=~p code=~p~n", [Status, Code]),
    %% 五表 After 计数
    After = counts(Q),
    Delta = lists:zipwith(
        fun
            ({K, B}, {K, A}) -> {K, A - B};
            ({K, _B}, {K2, _A}) -> erlang:error({count_key_mismatch, K, K2})
        end,
        Before,
        After
    ),
    io:format("delta=~p~n", [Delta]),
    ZeroDelta = [K || {K, D} <- Delta, D =/= 0],
    Assertions = [
        {reject_409, Status =:= 409},
        {code_cs_session_required, Code =:= <<"cs_session_required">>},
        {five_tables_zero_delta, ZeroDelta =:= []},
        {conversation_exists_in_org, element(2, lists:keyfind(conversation, 1, Before)) >= 1},
        {no_open_session_seed, element(2, lists:keyfind(css_session, 1, Before)) =:= 0}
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
            io:format("E2E06_LEG_OK delta_clean=true~n", []),
            {ok, #{}};
        _ ->
            io:format("E2E06_LEG_FAIL ~p ~p~n", [Failed, Delta]),
            {error, Failed}
    end.

counts(Q) ->
    {ok, CssL} = count(
        Q,
        <<"customer_service_session">>,
        <<" WHERE organization_id=", (i(?ORG))/binary>>
    ),
    {ok, CtL} = count(
        Q,
        <<"enterprise_contact">>,
        <<" WHERE organization_id=", (i(?ORG))/binary>>
    ),
    {ok, ConvL} = count(
        Q,
        <<"enterprise_conversation">>,
        <<" WHERE organization_id=", (i(?ORG))/binary>>
    ),
    %% O-10（Q1 移交）：message/bot_delivery 同改 org-scoped——并行跑腿时
    %% 全表计数会互染；enterprise_message.organization_id 与
    %% bot_delivery.ewh_owner_organization_id 均为归属列
    {ok, MsgL} = count(
        Q,
        <<"enterprise_message">>,
        <<" WHERE organization_id=", (i(?ORG))/binary>>
    ),
    {ok, Bdl} = count(
        Q,
        <<"bot_delivery">>,
        <<" WHERE ewh_owner_organization_id=", (i(?ORG))/binary>>
    ),
    N = fun([#{<<"n">> := V}]) -> V end,
    [
        {css_session, N(CssL)},
        {contact, N(CtL)},
        {conversation, N(ConvL)},
        {message, N(MsgL)},
        {bot_delivery, N(Bdl)}
    ].

count(Q, Tb, Where) ->
    Q(<<"SELECT count(*)::int AS n FROM ", Tb/binary, Where/binary>>, []).

i(N) -> integer_to_binary(N).

seed(Q) ->
    Exists = fun(Tb, Id) ->
        case Q(<<"SELECT 1 AS one FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
            {ok, [_ | _]} -> true;
            _ -> false
        end
    end,
    case Exists(<<"\"user\"">>, ?OWNER) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv)"
                    " VALUES ($1,'x','t99036_e2e06_owner','127.0.0.1','x')"
                >>,
                [?OWNER]
            ),
            ok
    end,
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t99036_e2e06_org',$2,'active',"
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
                    " updated_at) VALUES ($1,'e2e06-sys','e2e06-sys-display','active',1,"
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
    case Exists(<<"workspace">>, ?WS) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO workspace (id, name, owner_id, status, type, branding,"
                    " created_at, updated_at, organization_id, version)"
                    " VALUES ($1,'e2e06-ws',$2,'active','enterprise','{}'::jsonb,"
                    " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP,$3,1)"
                >>,
                [?WS, ?OWNER, ?ORG]
            ),
            ok
    end,
    case Exists(<<"enterprise_contact">>, ?CONTACT) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO enterprise_contact (id, organization_id, imboy_user_id,"
                    " status, display_name, version) "
                    "VALUES ($1,$2,NULL,'active','e2e06-visitor',1)"
                >>,
                [?CONTACT, ?ORG]
            ),
            ok
    end,
    case Exists(<<"enterprise_conversation">>, ?CONV) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO enterprise_conversation (id, organization_id, workspace_id,"
                    " contact_id, status, version) "
                    "VALUES ($1,$2,$3,$4,'active',1)"
                >>,
                [?CONV, ?ORG, ?WS, ?CONTACT]
            ),
            ok
    end,
    ok.
