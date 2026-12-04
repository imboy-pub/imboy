%% e2e05_leg — E2E05 顾客首次主动咨询腿（RUN01；G5PREP audit E5-0 零漂移卡 +
%% Q1 余腿判据清单 §E2E05）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真链；段位 99038xxx 独占）：
%%   1. widget bootstrap（POST /api/v1/cs/widget/bootstrap，Origin 头 +
%%      public_widget_id/subject_id）→ 签发 visit secret + contact（首咨询建档）；
%%   2. 访客开客服会话（POST /api/v1/cs/widget/sessions，x-cs-visit-token 头）
%%      → customer_service_session 新行（status='queued'，开放态）+ 服务端经
%%      enterprise facade 打开 conversation（workspace 走 00000135 确定性链）；
%%   3. 访客消息（POST .../sessions/:id/messages）→ 200；
%%   4. 坐席回复（POST /api/v1/enterprise/organizations/:org/conversations/:id/messages，
%%      cs_seat JWT + customer_service assignment）→ 200（双向收发）；
%%   5. DB oracle：三表行存在且归属链逐字命中；开放唯一 uq_csss_org_conv_open
%%      （00000125:209-211，谓词 `status <> 'closed'`）计数=1 且索引定义命中。
-module(e2e05_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 99038001).
-define(OWNER, 99038002).
-define(WS, 99038010).
-define(IDENTITY, 99038020).
-define(INSTALL, 99038030).
-define(ASSIGNMENT, 99038040).
-define(POLICY, 99038050).
-define(PUBLIC_WIDGET, <<"e2e05-public-widget-99038030">>).
-define(ORIGIN, <<"http://127.0.0.1:9800">>).
-define(SUBJECT, <<"e2e05-visitor-subject-0001">>).
-define(VMSG, <<"e2e05-visitor-msg-0001">>).
-define(SMSG, <<"e2e05-seat-reply-0001">>).
-define(BOOTSTRAP_PATH, <<"/api/v1/cs/widget/bootstrap">>).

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
    Jwt = jwt(?OWNER),
    %% 1) widget bootstrap：签发 visit secret + contact（首咨询建档点）
    BBody = jsone:encode(#{
        <<"public_widget_id">> => ?PUBLIC_WIDGET,
        <<"subject_id">> => ?SUBJECT
    }),
    BHdr = #{
        <<"content-type">> => <<"application/json">>,
        <<"origin">> => ?ORIGIN
    },
    {SB, _HB, BB} =
        e2e_http_driver:request(base(), <<"POST">>, ?BOOTSTRAP_PATH, BHdr, BBody),
    BEnv = decode(BB),
    BPayload = payload(BEnv),
    Secret = maps:get(<<"secret">>, BPayload, undefined),
    ContactId = int_of(maps:get(<<"contact_id">>, BPayload, undefined)),
    InstId = int_of(maps:get(<<"installation_id">>, BPayload, undefined)),
    io:format(
        "bootstrap_status=~p contact_id=~p installation_id=~p raw=~s~n",
        [SB, ContactId, InstId, clip(BB)]
    ),
    %% 2) 访客开客服会话（令牌作用域派生 Org/contact/conversation）
    SessPath = <<
        "/api/v1/cs/widget/sessions?installation_id=",
        (ibin(?INSTALL))/binary
    >>,
    SessHdr = visit_hdr(Secret),
    {SS, _HS, BS} =
        e2e_http_driver:request(base(), <<"POST">>, SessPath, SessHdr, <<"{}">>),
    SessEnv = decode(BS),
    SessPayload = payload(SessEnv),
    SessionId = int_of(maps:get(<<"session_id">>, SessPayload, undefined)),
    ConvId = int_of(maps:get(<<"conversation_id">>, SessPayload, undefined)),
    SessStatus = maps:get(<<"status">>, SessPayload, undefined),
    io:format(
        "session_status=~p session_id=~p conversation_id=~p status=~p raw=~s~n",
        [SS, SessionId, ConvId, SessStatus, clip(BS)]
    ),
    %% 3) 访客消息（入站；client_msg_id 幂等，重跑不增行）
    VPath = <<
        "/api/v1/cs/widget/sessions/",
        (ibin(SessionId))/binary,
        "/messages?installation_id=",
        (ibin(?INSTALL))/binary
    >>,
    VBody = jsone:encode(#{
        <<"client_msg_id">> => ?VMSG,
        <<"body">> => <<"visitor first consultation message">>
    }),
    {SV, _HV, BV} = e2e_http_driver:request(base(), <<"POST">>, VPath, SessHdr, VBody),
    VPayload = payload(decode(BV)),
    io:format("visitor_message_status=~p raw=~s~n", [SV, clip(BV)]),
    %% 3b) 坐席接单（claim，queued→active；重跑幂等：已 active 则跳过）
    {ok, [S0Row | _]} = Q(
        <<
            "SELECT status, version, business_identity_id"
            " FROM customer_service_session WHERE id=$1"
        >>,
        [SessionId]
    ),
    S0Status = maps:get(<<"status">>, S0Row, undefined),
    S0Version = maps:get(<<"version">>, S0Row, -1),
    case S0Status of
        <<"queued">> ->
            CPath = <<
                "/api/v1/cs/organizations/",
                (ibin(?ORG))/binary,
                "/sessions/",
                (ibin(SessionId))/binary,
                "/claim?workspace_id=",
                (ibin(?WS))/binary
            >>,
            CBody = jsone:encode(#{<<"expected_version">> => S0Version}),
            {SC, _HC, BC} =
                e2e_http_driver:request(
                    base(), <<"POST">>, CPath, e2e_http_driver:app_jwt_headers(Jwt), CBody
                ),
            io:format("claim_status=~p expected_version=~p raw=~s~n", [
                SC, S0Version, clip(BC)
            ]),
            put(claim_status, SC),
            put(claim_mode, claimed);
        _AlreadyActiveOrOther ->
            io:format("claim_skipped status=~p~n", [S0Status]),
            put(claim_status, 0),
            put(claim_mode, already_active)
    end,
    %% 4) 坐席回复（出站；cs_seat JWT + customer_service assignment）
    EPath = <<
        "/api/v1/enterprise/organizations/",
        (ibin(?ORG))/binary,
        "/conversations/",
        (ibin(ConvId))/binary,
        "/messages"
    >>,
    EBody = jsone:encode(#{
        <<"workspace_id">> => ibin(?WS),
        <<"client_msg_id">> => ?SMSG,
        <<"sender_type">> => <<"business_identity">>,
        <<"body">> => <<"human agent reply message">>
    }),
    {SR, _HR, BR} =
        e2e_http_driver:request(
            base(), <<"POST">>, EPath, e2e_http_driver:app_jwt_headers(Jwt), EBody
        ),
    RPayload = payload(decode(BR)),
    io:format("seat_reply_status=~p raw=~s~n", [SR, clip(BR)]),
    %% 5) DB oracle（三表归属链 + 开放唯一 + 双向消息行）
    {ok, [CRow | _]} = Q(
        <<"SELECT organization_id, status FROM enterprise_contact WHERE id=$1">>,
        [ContactId]
    ),
    {ok, [ConvRow | _]} = Q(
        <<
            "SELECT organization_id, workspace_id, contact_id, status"
            " FROM enterprise_conversation WHERE id=$1"
        >>,
        [ConvId]
    ),
    {ok, [SRow | _]} = Q(
        <<
            "SELECT organization_id, workspace_id, contact_id, conversation_id,"
            " status, business_identity_id"
            " FROM customer_service_session WHERE id=$1"
        >>,
        [SessionId]
    ),
    {ok, OpenCntRows} = Q(
        <<
            "SELECT count(*) AS n FROM customer_service_session"
            " WHERE organization_id=$1 AND conversation_id=$2 AND status <> 'closed'"
        >>,
        [?ORG, ConvId]
    ),
    OpenCnt = maps:get(<<"n">>, hd(OpenCntRows), -1),
    {ok, IdxRows} = Q(
        <<
            "SELECT indexdef FROM pg_indexes"
            " WHERE schemaname='public' AND indexname='uq_csss_org_conv_open'"
        >>,
        []
    ),
    IdxDef =
        case IdxRows of
            [IRow | _] -> maps:get(<<"indexdef">>, IRow, <<>>);
            [] -> <<>>
        end,
    {ok, [MsgCntRow | _]} = Q(
        <<
            "SELECT count(*) FILTER (WHERE sender_type='contact') AS inbound,"
            " count(*) FILTER (WHERE sender_type='business_identity') AS outbound"
            " FROM enterprise_message WHERE organization_id=$1 AND conversation_id=$2"
        >>,
        [?ORG, ConvId]
    ),
    Inbound = maps:get(<<"inbound">>, MsgCntRow, -1),
    Outbound = maps:get(<<"outbound">>, MsgCntRow, -1),
    Assertions = [
        {bootstrap_200, SB =:= 200},
        {bootstrap_secret_issued, is_binary(Secret) andalso Secret =/= <<>>},
        {bootstrap_installation_matches, InstId =:= ?INSTALL},
        {session_create_200, SS =:= 200},
        %% 开放态断言按 Q1 判据（§E2E05-2：status <> 'closed'，实值 queued/active）
        %% ——重跑时同一 subject 复用既有会话（可能已 active），禁写死 'queued'
        %% 否则腿不可重跑（首跑 22/22 绿、复跑必红）。
        {session_open_not_closed, lists:member(SessStatus, [<<"queued">>, <<"active">>])},
        {session_id_returned, is_integer(SessionId) andalso SessionId > 0},
        {conversation_id_returned, is_integer(ConvId) andalso ConvId > 0},
        {visitor_message_200, SV =:= 200},
        {visitor_message_accepted, maps:get(<<"accepted">>, VPayload, false) =:= true},
        {claim_200_or_idempotent,
            (get(claim_mode) =:= claimed andalso get(claim_status) =:= 200) orelse
                get(claim_mode) =:= already_active},
        {seat_reply_200, SR =:= 200},
        {seat_reply_accepted, maps:get(<<"accepted">>, RPayload, false) =:= true},
        {contact_row_org, maps:get(<<"organization_id">>, CRow, -1) =:= ?ORG},
        {contact_row_active, maps:get(<<"status">>, CRow, undefined) =:= <<"active">>},
        {conversation_row_chain,
            maps:get(<<"organization_id">>, ConvRow, -1) =:= ?ORG andalso
                maps:get(<<"workspace_id">>, ConvRow, -1) =:= ?WS andalso
                maps:get(<<"contact_id">>, ConvRow, -1) =:= ContactId},
        {session_row_chain,
            maps:get(<<"organization_id">>, SRow, -1) =:= ?ORG andalso
                maps:get(<<"workspace_id">>, SRow, -1) =:= ?WS andalso
                maps:get(<<"contact_id">>, SRow, -1) =:= ContactId andalso
                maps:get(<<"conversation_id">>, SRow, -1) =:= ConvId},
        {session_open_predicate, maps:get(<<"status">>, SRow, closed) =/= <<"closed">>},
        {session_active_with_seat,
            maps:get(<<"status">>, SRow, undefined) =:= <<"active">> andalso
                maps:get(<<"business_identity_id">>, SRow, null) =:= ?IDENTITY},
        %% uq_csss_org_conv_open 开放唯一：同 (org, conv) 恰一条开放会话
        {open_unique_count_one, OpenCnt =:= 1},
        {open_unique_indexdef, binary:match(IdxDef, <<"status <> 'closed'">>) =/= nomatch},
        {bidirectional_inbound_row, Inbound =:= 1},
        {bidirectional_outbound_row, Outbound =:= 1}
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
            io:format(
                "E2E05_LEG_OK ~p/~p~n",
                [length(Assertions), length(Assertions)]
            ),
            {ok, #{
                session_id => SessionId,
                conversation_id => ConvId,
                contact_id => ContactId
            }};
        _ ->
            io:format("E2E05_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

%% ===================================================================
%% seed（99038xxx 段独占；23505→duplicate_skipped 非失败）
%% ===================================================================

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
                    " VALUES ($1,'x','t99038_e2e05_seat','127.0.0.1','x')"
                >>,
                [?OWNER]
            )
    end,
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t99038_e2e05_org',$2,'active',"
                    "'{}'::jsonb,'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                >>,
                [?ORG, ?OWNER]
            )
    end,
    case Exists(<<"workspace">>, ?WS) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO workspace (id, name, owner_id, status, type, branding,"
                    " created_at, updated_at, organization_id, version)"
                    " VALUES ($1,'t99038_e2e05_ws',$2,'active','enterprise','{}'::jsonb,"
                    " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP,$3,1)"
                >>,
                [?WS, ?OWNER, ?ORG]
            )
    end,
    case Exists(<<"organization_business_identity">>, ?IDENTITY) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization_business_identity"
                    " (id, organization_id, function_key, display_name, status, version,"
                    " created_by_user_id)"
                    " VALUES ($1,$2,'customer_service','e2e05-intake','active',1,$3)"
                >>,
                [?IDENTITY, ?ORG, ?OWNER]
            )
    end,
    %% 接待座席（intake identity 派生源：enabled + customer_service 的最小
    %% business_identity_id）——widget 开会话的服务端事实锚。
    case
        Q(
            <<
                "SELECT 1 AS one FROM customer_service_seat"
                " WHERE organization_id=$1 AND business_identity_id=$2"
            >>,
            [?ORG, ?IDENTITY]
        )
    of
        {ok, [_ | _]} ->
            ok;
        _ ->
            Q(
                <<
                    "INSERT INTO customer_service_seat"
                    " (organization_id, business_identity_id, function_key, enabled,"
                    " max_concurrent, created_by_user_id)"
                    " VALUES ($1,$2,'customer_service',true,5,$3)"
                >>,
                [?ORG, ?IDENTITY, ?OWNER]
            )
    end,
    %% 坐席用户事实（cs_seat：active member + active assignment），供坐席回复腿
    Q(
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status)"
            " VALUES ($1,$2,'owner','active')"
            " ON CONFLICT (organization_id, user_id) DO UPDATE SET status='active'"
        >>,
        [?ORG, ?OWNER]
    ),
    case Exists(<<"organization_business_identity_assignment">>, ?ASSIGNMENT) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization_business_identity_assignment"
                    " (id, organization_id, business_identity_id, function_key, user_id,"
                    " status, assigned_by, version)"
                    " VALUES ($1,$2,$3,'customer_service',$4,'active',$4,1)"
                >>,
                [?ASSIGNMENT, ?ORG, ?IDENTITY, ?OWNER]
            )
    end,
    %% 企业消息保留策略快照（canonical 事务 latest_policy 缺行即
    %% missing_retention_policy 500；V1 本地 fixture 口径=1095 天）
    case
        Q(
            <<
                "SELECT 1 AS one FROM enterprise_retention_policy"
                " WHERE organization_id=$1 AND workspace_id=$2"
                " AND data_class='enterprise_message' AND version=1"
            >>,
            [?ORG, ?WS]
        )
    of
        {ok, [_ | _]} ->
            ok;
        _ ->
            Q(
                <<
                    "INSERT INTO enterprise_retention_policy"
                    " (id, organization_id, workspace_id, data_class, version,"
                    " retention_days, trigger_event, created_by_user_id)"
                    " VALUES ($1,$2,$3,'enterprise_message',1,1095,'message.accept',$4)"
                >>,
                [?POLICY, ?ORG, ?WS, ?OWNER]
            )
    end,
    case Exists(<<"customer_service_widget_installation">>, ?INSTALL) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO customer_service_widget_installation"
                    " (id, organization_id, public_widget_id, display_name,"
                    " allowed_origins, branding, consent_version, created_by_user_id)"
                    " VALUES ($1,$2,$3,'e2e05-widget',$4::jsonb,'{}'::jsonb,"
                    " 'e2e05-consent-v1',$5)"
                >>,
                [?INSTALL, ?ORG, ?PUBLIC_WIDGET, jsone:encode([?ORIGIN]), ?OWNER]
            )
    end,
    ok.

%% ===================================================================
%% helpers
%% ===================================================================

jwt(Uid) ->
    Key = config_ds:env(jwt_key, <<>>),
    Now = erlang:system_time(second),
    imboy_jwt:sign(
        #{
            <<"uid">> => Uid,
            <<"exp">> => Now + 3600,
            <<"sub">> => <<"tk">>,
            <<"did">> => <<>>
        },
        Key
    ).

visit_hdr(Secret) ->
    #{
        <<"content-type">> => <<"application/json">>,
        <<"x-cs-visit-token">> => Secret
    }.

decode(Bin) ->
    try jsone:decode(Bin) of
        Decoded -> Decoded
    catch
        _:_ -> #{}
    end.

payload(Env) when is_map(Env) ->
    case maps:get(<<"payload">>, Env, undefined) of
        P when is_map(P) -> P;
        _ -> Env
    end;
payload(_Other) ->
    #{}.

int_of(Value) when is_integer(Value) ->
    Value;
int_of(Value) when is_binary(Value) ->
    try
        binary_to_integer(Value)
    catch
        _:_ -> undefined
    end;
int_of(_Other) ->
    undefined.

ibin(Value) ->
    integer_to_binary(Value).

clip(Bin) when is_binary(Bin) ->
    binary:part(Bin, 0, min(220, byte_size(Bin)));
clip(Other) ->
    Other.
