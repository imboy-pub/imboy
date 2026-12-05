%% e2e07_leg — E2E07 已开放会话自动通知受理腿（RUN01；锚点审计 §2 E2E07 修正锚）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真签）：
%%   种子开放 CS 会话（status='queued'——E7-2 门谓词逐字 `status <> 'closed'`，
%%   queued/active 均算开放）→
%%   INT-56 门过正例 → 200 受理回执三键 {accepted,conversation_id,notification}
%%   （E7-1 新锚：骨架边界——正例断言=回执三键+幂等存证行，消息行落库断言
%%   挂 INT01 O-06 拍板后补，本腿不写）；
%%   幂等重放（O-08）：同 key 同 body → 存证快照 200；关闭会话后再重放
%%   仍 200（幂等语义=首次受理结果，不再过门）。
-module(e2e07_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 9903701).
-define(OWNER, 9903702).
-define(SYS, 9903703).
-define(SECRET, <<"e2e07_sys_key_secret_0123456789abcdef">>).
-define(EXT_ORG, <<"EXT-99037901">>).
-define(WS, 99037301).
-define(CONTACT, 99037201).
-define(CONV, 99037101).
-define(SESSION, 99037401).
-define(IKEY, <<"e2e07-ikey-accept-0001">>).
base() ->
    case os:getenv("E2E_BASE") of
        false -> <<"http://127.0.0.1:9800">>;
        B -> list_to_binary(B)
    end.
-define(NOTIF_PATH,
    <<"/api/internal/v1/conversations/99037101/notifications">>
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
    Body = jsone:encode(#{
        <<"title">> => <<"e2e07-approved-notification">>,
        <<"content">> => <<"system notification with open cs session">>
    }),
    Headers = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?NOTIF_PATH,
        Body,
        OrgHdr#{<<"idempotency-key">> => ?IKEY}
    ),
    %% 正例：门过受理 → 200 回执三键
    {Status, _H, RBody} =
        e2e_http_driver:request(base(), <<"POST">>, ?NOTIF_PATH, Headers, Body),
    Env = jsone:decode(RBody),
    io:format(
        "accept_status=~p body=~s~n",
        [Status, binary:part(RBody, 0, min(200, byte_size(RBody)))]
    ),
    %% 幂等存证 oracle：must_complete 行 response_code=200
    {ok, IdemRows} = Q(
        <<
            "SELECT response_code::int AS rc FROM enterprise_internal_idempotency "
            "WHERE organization_id=$1 AND idempotency_key=$2"
        >>,
        [?ORG, ?IKEY]
    ),
    Rc =
        case IdemRows of
            [Row | _] -> maps:get(<<"rc">>, Row);
            [] -> null
        end,
    %% 幂等重放：同 key 同 body → 存证快照重放 200
    ReplayHdr = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?NOTIF_PATH,
        Body,
        OrgHdr#{<<"idempotency-key">> => ?IKEY}
    ),
    {SReplay, _HR, _BReplay} =
        e2e_http_driver:request(base(), <<"POST">>, ?NOTIF_PATH, ReplayHdr, Body),
    %% 关闭会话后再重放 → 仍 200（O-08：不再过门）
    {ok, _} = Q(
        <<
            "UPDATE customer_service_session SET status='closed', closed_at=CURRENT_TIMESTAMP,"
            " version=version+1 WHERE id=$1"
        >>,
        [?SESSION]
    ),
    %% 重发必须重签（同头组复用=同 nonce 撞 internal 签名层——e2e09 重签先例）
    ReplayHdr2 = e2e_http_driver:ibs_headers(
        Credential,
        <<"POST">>,
        ?NOTIF_PATH,
        Body,
        OrgHdr#{<<"idempotency-key">> => ?IKEY}
    ),
    {SReplayClosed, _, BReplayClosed} =
        e2e_http_driver:request(base(), <<"POST">>, ?NOTIF_PATH, ReplayHdr2, Body),
    io:format(
        "replay_closed_status=~p raw=~s~n",
        [
            SReplayClosed,
            binary:part(BReplayClosed, 0, min(200, byte_size(BReplayClosed)))
        ]
    ),
    Assertions = [
        {accept_200, Status =:= 200},
        {receipt_accepted_key, maps:get(<<"accepted">>, Env, false) =:= true},
        {receipt_conversation_key, maps:get(<<"conversation_id">>, Env, 0) =:= ?CONV},
        {receipt_notification_key, maps:get(<<"notification">>, Env, undefined) =:= <<"accepted">>},
        {idem_row_must_complete_200, Rc =:= 200},
        {idem_replay_200, SReplay =:= 200},
        {replay_after_close_200, SReplayClosed =:= 200}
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
            io:format("E2E07_LEG_OK idem_rc=~p~n", [Rc]),
            {ok, #{idem_rc => Rc}};
        _ ->
            io:format("E2E07_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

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
                    " VALUES ($1,'x','t99037_e2e07_owner','127.0.0.1','x')"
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
                    " created_at, updated_at) VALUES ($1,'t99037_e2e07_org',$2,'active',"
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
                    " updated_at) VALUES ($1,'e2e07-sys','e2e07-sys-display','active',1,"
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
                    " VALUES ($1,'e2e07-ws',$2,'active','enterprise','{}'::jsonb,"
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
                    "VALUES ($1,$2,NULL,'active','e2e07-visitor',1)"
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
    %% 开放 CS 会话（queued 合法态：business_identity_id 必空——
    %% ck_csss_queued_no_identity；门谓词 `status <> 'closed'` 命中）
    case Exists(<<"customer_service_session">>, ?SESSION) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO customer_service_session (id, organization_id, workspace_id,"
                    " contact_id, conversation_id, status, version) "
                    "VALUES ($1,$2,$3,$4,$5,'queued',1)"
                >>,
                [?SESSION, ?ORG, ?WS, ?CONTACT, ?CONV]
            ),
            ok
    end,
    ok.
