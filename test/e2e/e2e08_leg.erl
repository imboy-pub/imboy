%% e2e08_leg — E2E08 Visitor→Human 升级腿（RUN01；G5PREP audit §2/E8-1..4 +
%% Q1 余腿判据清单 §E2E08）。
%%
%% 链路（栈 VM 同路径，A 轨 HTTP 真链；段位 99038xxx 独占，与 E2E05 共段不撞号）：
%%   1. widget bootstrap 建 contact（主访客）+ 访客开会话 + 访客消息
%%      → 历史行（session/message/asset/rating 载体）就位；
%%   2. 历史快照 Before（会话行 status/rating/version/updated_at + 三表计数）；
%%   3. POST /api/v1/cs/organizations/:org_id/contact/human-link
%%      双凭证（x-cs-visit-token + Authorization JWT）→ 200 linked；
%%   4. 幂等重放同请求 → 200 already_linked + 同 binding_id + 审计零追加；
%%   5. 历史快照 After 与 Before 逐字段相等（insert-only：零 UPDATE/DELETE）；
%%   6. DB oracle：active 绑定恰一行（user_id=Human A）、审计恰一行
%%      contact.human_linked/actor_kind=visitor、token 未吊销；
%%   7. 负例（E8-2/E8-4）：credential_invalid 401 / 缺 visit 头
%%      credential_missing 401 / 跨企单断言 credential_invalid 401 /
%%      contact_already_bound 409 / contact_human_binding_retired 409 /
%%      请求体带标识字段 422 unexpected_argument。
-module(e2e08_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

%% 段位 99038xxx（G-5：与 E2E05 共段，号段内互斥）
-define(ORG, 99038101).
-define(HUMAN_A, 99038102).
-define(HUMAN_B, 99038103).
%% HUMAN_C：无任何 active 绑定——contact_already_bound 负例的干净主体
%% （用 HUMAN_A 会先撞 uq_echb_org_user_active，翻成 human_contact_slot_conflict）
-define(HUMAN_C, 99038104).
-define(WS, 99038110).
-define(IDENTITY, 99038120).
-define(INSTALL, 99038130).
-define(ASSIGNMENT, 99038140).
-define(POLICY, 99038150).
-define(BOUND_ROW, 99038160).
-define(RETIRED_ROW, 99038161).
%% 跨企负例目标 org：刻意不存在的 Org（token digest 在库内物理命中不了行）
-define(FOREIGN_ORG, 99038199).
-define(PUBLIC_WIDGET, <<"e2e08-public-widget-99038130">>).
-define(ORIGIN, <<"http://127.0.0.1:9800">>).
-define(SUBJ_MAIN, <<"e2e08-visitor-subject-main-0001">>).
-define(SUBJ_BOUND, <<"e2e08-visitor-subject-bound-0002">>).
-define(SUBJ_RETIRED, <<"e2e08-visitor-subject-retired-0003">>).
-define(SUBJ_SLOT, <<"e2e08-visitor-subject-slot-0004">>).
-define(VMSG, <<"e2e08-visitor-history-msg-0001">>).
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
    JwtA = jwt(?HUMAN_A),
    %% 1) 主访客建档（bootstrap）→ 开会话 → 发消息（历史行就位）
    {Secret, ContactId} = bootstrap(?SUBJ_MAIN),
    {SessionId, ConvId} = open_session(Secret),
    post_visitor_message(Secret, SessionId),
    io:format("main contact_id=~p session_id=~p conversation_id=~p~n", [
        ContactId, SessionId, ConvId
    ]),
    %% 2) 历史快照 Before
    Before = history_snapshot(Q, ContactId, SessionId, ConvId),
    %% 3) 升级关联（双凭证）
    {L1Status, L1Env} = human_link(?ORG, Secret, JwtA, #{}),
    L1 = payload(L1Env),
    io:format("link_status=~p payload=~p~n", [L1Status, L1]),
    BindingId = int_of(maps:get(<<"binding_id">>, L1, undefined)),
    AuditAfterFirst = audit_count(Q, ContactId),
    %% 4) 幂等重放（同凭证同体；PREP-08 §C.2：不写第二条审计）
    {L2Status, L2Env} = human_link(?ORG, Secret, JwtA, #{}),
    L2 = payload(L2Env),
    BindingId2 = int_of(maps:get(<<"binding_id">>, L2, undefined)),
    AuditAfterReplay = audit_count(Q, ContactId),
    io:format("replay_status=~p payload=~p~n", [L2Status, L2]),
    %% 5) 历史快照 After
    After = history_snapshot(Q, ContactId, SessionId, ConvId),
    %% 6) DB oracle
    {ok, BindRows} = Q(
        <<
            "SELECT user_id, binding_retired FROM enterprise_contact_human_binding"
            " WHERE organization_id=$1 AND contact_id=$2 AND NOT binding_retired"
        >>,
        [?ORG, ContactId]
    ),
    {ok, TokRows} = Q(
        <<
            "SELECT revoked_at FROM customer_service_visit_token"
            " WHERE organization_id=$1 AND contact_id=$2"
        >>,
        [?ORG, ContactId]
    ),
    %% 7) 负例族
    NegMissing = neg(?ORG, undefined, JwtA, #{}),
    NegInvalid = neg(?ORG, <<"e2e08-bogus-visit-token-0001">>, JwtA, #{}),
    %% E8-4：跨企 token —— 单断言收敛 credential_invalid（禁复活双分支）
    NegCrossOrg = neg(?FOREIGN_ORG, Secret, JwtA, #{}),
    {SecretBound, ContactBound} = bootstrap(?SUBJ_BOUND),
    ensure_active_binding(Q, ?BOUND_ROW, ContactBound, ?HUMAN_B),
    NegBound = neg(?ORG, SecretBound, jwt(?HUMAN_C), #{}),
    {SecretRetired, ContactRetired} = bootstrap(?SUBJ_RETIRED),
    ensure_retired_binding(Q, ?RETIRED_ROW, ContactRetired, ?HUMAN_B),
    NegRetired = neg(?ORG, SecretRetired, JwtA, #{}),
    %% 一客多号（PRD §3.9-7 / ADR-06）：HUMAN_A 已绑主 contact，再绑新
    %% contact（无他人绑定）→ uq_echb_org_user_active 裁决
    {SecretSlot, _ContactSlot} = bootstrap(?SUBJ_SLOT),
    NegSlot = neg(?ORG, SecretSlot, JwtA, #{}),
    %% 请求体零标识字段（PREP-08 §A.2/N9）：带 contact_id 即 422
    NegBodyField = neg(?ORG, Secret, JwtA, #{<<"contact_id">> => ibin(?HUMAN_B)}),
    Assertions = [
        {link_200, L1Status =:= 200},
        {link_linked_or_idempotent,
            lists:member(maps:get(<<"status">>, L1, undefined), [
                <<"linked">>, <<"already_linked">>
            ])},
        {link_binding_id_returned, is_integer(BindingId) andalso BindingId > 0},
        {link_contact_id_from_token,
            int_of(maps:get(<<"contact_id">>, L1, undefined)) =:= ContactId},
        {link_user_id_human_a, int_of(maps:get(<<"user_id">>, L1, undefined)) =:= ?HUMAN_A},
        {replay_200, L2Status =:= 200},
        {replay_already_linked, maps:get(<<"status">>, L2, undefined) =:= <<"already_linked">>},
        {replay_same_binding, BindingId2 =:= BindingId},
        {audit_exactly_one_after_first, AuditAfterFirst =:= 1},
        {audit_no_append_on_replay, AuditAfterReplay =:= AuditAfterFirst},
        {binding_active_single_row, length(BindRows) =:= 1},
        {binding_row_human_a,
            length(BindRows) =:= 1 andalso
                maps:get(<<"user_id">>, hd(BindRows), undefined) =:= ?HUMAN_A},
        {binding_row_not_retired,
            length(BindRows) =:= 1 andalso
                maps:get(<<"binding_retired">>, hd(BindRows), true) =:= false},
        {visit_token_not_revoked,
            length(TokRows) >= 1 andalso
                lists:all(
                    fun(R) -> maps:get(<<"revoked_at">>, R, undefined) =:= null end, TokRows
                )},
        %% 历史连续性：会话行逐字段零改写（insert-only 证明点）
        {history_session_row_unchanged,
            maps:get(session_row, Before) =:= maps:get(session_row, After)},
        {history_session_count_unchanged,
            maps:get(session_count, Before) =:= maps:get(session_count, After)},
        {history_message_count_unchanged,
            maps:get(message_count, Before) =:= maps:get(message_count, After)},
        {history_asset_count_unchanged,
            maps:get(asset_count, Before) =:= maps:get(asset_count, After)},
        {history_message_rows_present, maps:get(message_count, Before) >= 1},
        %% 负例（G-4：HTTP 档 + 码名双钉，禁 orelse 放宽）
        {neg_missing_token_401, element(1, NegMissing) =:= 401},
        {neg_missing_token_credential_missing, element(2, NegMissing) =:= <<"credential_missing">>},
        {neg_invalid_token_401, element(1, NegInvalid) =:= 401},
        {neg_invalid_token_credential_invalid, element(2, NegInvalid) =:= <<"credential_invalid">>},
        {neg_cross_org_401, element(1, NegCrossOrg) =:= 401},
        {neg_cross_org_credential_invalid, element(2, NegCrossOrg) =:= <<"credential_invalid">>},
        {neg_contact_already_bound_409, element(1, NegBound) =:= 409},
        {neg_contact_already_bound_code, element(2, NegBound) =:= <<"contact_already_bound">>},
        {neg_retired_409, element(1, NegRetired) =:= 409},
        {neg_retired_code, element(2, NegRetired) =:= <<"contact_human_binding_retired">>},
        {neg_human_slot_conflict_409, element(1, NegSlot) =:= 409},
        {neg_human_slot_conflict_code, element(2, NegSlot) =:= <<"human_contact_slot_conflict">>},
        {neg_body_identity_field_422, element(1, NegBodyField) =:= 422},
        {neg_body_identity_field_code, element(2, NegBodyField) =:= <<"unexpected_argument">>}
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
            io:format("E2E08_LEG_OK ~p/~p~n", [
                length(Assertions), length(Assertions)
            ]),
            {ok, #{
                contact_id => ContactId,
                session_id => SessionId,
                conversation_id => ConvId,
                binding_id => BindingId
            }};
        _ ->
            io:format("E2E08_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

%% ===================================================================
%% 链路步骤
%% ===================================================================

bootstrap(Subject) ->
    Body = jsone:encode(#{
        <<"public_widget_id">> => ?PUBLIC_WIDGET,
        <<"subject_id">> => Subject
    }),
    Hdr = #{
        <<"content-type">> => <<"application/json">>,
        <<"origin">> => ?ORIGIN
    },
    {Status, _H, RBody} =
        e2e_http_driver:request(base(), <<"POST">>, ?BOOTSTRAP_PATH, Hdr, Body),
    P = payload(decode(RBody)),
    Secret = maps:get(<<"secret">>, P, undefined),
    ContactId = int_of(maps:get(<<"contact_id">>, P, undefined)),
    io:format("bootstrap subject=~s status=~p contact_id=~p raw=~s~n", [
        Subject, Status, ContactId, clip(RBody)
    ]),
    true = Status =:= 200 andalso is_binary(Secret) andalso is_integer(ContactId),
    {Secret, ContactId}.

open_session(Secret) ->
    Path = <<
        "/api/v1/cs/widget/sessions?installation_id=",
        (ibin(?INSTALL))/binary
    >>,
    {Status, _H, RBody} =
        e2e_http_driver:request(base(), <<"POST">>, Path, visit_hdr(Secret), <<"{}">>),
    P = payload(decode(RBody)),
    SessionId = int_of(maps:get(<<"session_id">>, P, undefined)),
    ConvId = int_of(maps:get(<<"conversation_id">>, P, undefined)),
    io:format("session status=~p session_id=~p conversation_id=~p raw=~s~n", [
        Status, SessionId, ConvId, clip(RBody)
    ]),
    true = Status =:= 200 andalso is_integer(SessionId) andalso is_integer(ConvId),
    {SessionId, ConvId}.

post_visitor_message(Secret, SessionId) ->
    Path = <<
        "/api/v1/cs/widget/sessions/",
        (ibin(SessionId))/binary,
        "/messages?installation_id=",
        (ibin(?INSTALL))/binary
    >>,
    Body = jsone:encode(#{
        <<"client_msg_id">> => ?VMSG,
        <<"body">> => <<"e2e08 visitor history message">>
    }),
    {Status, _H, RBody} =
        e2e_http_driver:request(base(), <<"POST">>, Path, visit_hdr(Secret), Body),
    io:format("visitor_message status=~p raw=~s~n", [Status, clip(RBody)]),
    true = Status =:= 200.

human_link(OrgId, Secret, Jwt, Extra) ->
    Path = <<
        "/api/v1/cs/organizations/",
        (ibin(OrgId))/binary,
        "/contact/human-link"
    >>,
    Hdr = (e2e_http_driver:app_jwt_headers(Jwt))#{<<"x-cs-visit-token">> => Secret},
    Body = jsone:encode(Extra),
    {Status, _H, RBody} = e2e_http_driver:request(base(), <<"POST">>, Path, Hdr, Body),
    {Status, decode(RBody)}.

%% 负例统一形态：返回 {HttpStatus, ErrorCodeName}
%% CS 面信封 = elib_response:reply_json_with_status：code 为 HTTP 档整数，
%% 业务码名在 msg（cs_http:reply_error → error_with_status(Status, tag, Status)）。
neg(OrgId, Secret, Jwt, Extra) ->
    {Status, Env} =
        case Secret of
            undefined ->
                Path = <<
                    "/api/v1/cs/organizations/",
                    (ibin(OrgId))/binary,
                    "/contact/human-link"
                >>,
                {S, _H, B} = e2e_http_driver:request(
                    base(),
                    <<"POST">>,
                    Path,
                    e2e_http_driver:app_jwt_headers(Jwt),
                    jsone:encode(Extra)
                ),
                {S, decode(B)};
            _ ->
                human_link(OrgId, Secret, Jwt, Extra)
        end,
    Code = maps:get(<<"msg">>, Env, undefined),
    io:format("neg status=~p code=~p envelope_code=~p~n", [
        Status, Code, maps:get(<<"code">>, Env, undefined)
    ]),
    {Status, Code}.

%% ===================================================================
%% 历史快照（insert-only 证明点：行级逐字段 + 三表计数）
%% ===================================================================

history_snapshot(Q, ContactId, SessionId, ConvId) ->
    {ok, [Row | _]} = Q(
        <<
            "SELECT status, rating, version, created_at, updated_at"
            " FROM customer_service_session WHERE id=$1"
        >>,
        [SessionId]
    ),
    {ok, [CntRow]} = Q(
        <<
            "SELECT count(*) AS n FROM customer_service_session"
            " WHERE organization_id=$1 AND contact_id=$2"
        >>,
        [?ORG, ContactId]
    ),
    {ok, [MsgRow]} = Q(
        <<
            "SELECT count(*) AS n FROM enterprise_message"
            " WHERE organization_id=$1 AND conversation_id=$2"
        >>,
        [?ORG, ConvId]
    ),
    {ok, [AssetRow]} = Q(
        <<
            "SELECT count(*) AS n FROM enterprise_asset"
            " WHERE organization_id=$1 AND conversation_id=$2"
        >>,
        [?ORG, ConvId]
    ),
    #{
        session_row => Row,
        session_count => maps:get(<<"n">>, CntRow, -1),
        message_count => maps:get(<<"n">>, MsgRow, -1),
        asset_count => maps:get(<<"n">>, AssetRow, -1)
    }.

audit_count(Q, ContactId) ->
    {ok, [R]} = Q(
        <<
            "SELECT count(*) AS n FROM customer_service_event"
            " WHERE organization_id=$1 AND action='contact.human_linked'"
            " AND actor_kind='visitor'"
            " AND (detail->>'contact_id')::bigint = $2"
        >>,
        [?ORG, ContactId]
    ),
    maps:get(<<"n">>, R, -1).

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
    lists:foreach(
        fun({Id, Account}) ->
            case Exists(<<"\"user\"">>, Id) of
                true ->
                    ok;
                false ->
                    Q(
                        <<
                            "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv,"
                            " account_type, status)"
                            " VALUES ($1,'x',$2,'127.0.0.1','x',0,1)"
                        >>,
                        [Id, Account]
                    )
            end
        end,
        [
            {?HUMAN_A, <<"t99038_e2e08_human_a">>},
            {?HUMAN_B, <<"t99038_e2e08_human_b">>},
            {?HUMAN_C, <<"t99038_e2e08_human_c">>}
        ]
    ),
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t99038_e2e08_org',$2,'active',"
                    "'{}'::jsonb,'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                >>,
                [?ORG, ?HUMAN_A]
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
                    " VALUES ($1,'t99038_e2e08_ws',$2,'active','enterprise','{}'::jsonb,"
                    " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP,$3,1)"
                >>,
                [?WS, ?HUMAN_A, ?ORG]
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
                    " VALUES ($1,$2,'customer_service','e2e08-intake','active',1,$3)"
                >>,
                [?IDENTITY, ?ORG, ?HUMAN_A]
            )
    end,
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
                [?ORG, ?IDENTITY, ?HUMAN_A]
            )
    end,
    Q(
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status)"
            " VALUES ($1,$2,'owner','active')"
            " ON CONFLICT (organization_id, user_id) DO UPDATE SET status='active'"
        >>,
        [?ORG, ?HUMAN_A]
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
                [?ASSIGNMENT, ?ORG, ?IDENTITY, ?HUMAN_A]
            )
    end,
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
                [?POLICY, ?ORG, ?WS, ?HUMAN_A]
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
                    " VALUES ($1,$2,$3,'e2e08-widget',$4::jsonb,'{}'::jsonb,"
                    " 'e2e08-consent-v1',$5)"
                >>,
                [?INSTALL, ?ORG, ?PUBLIC_WIDGET, jsone:encode([?ORIGIN]), ?HUMAN_A]
            )
    end,
    ok.

%% 负例夹具：contact 已绑他人（active）——幂等重跑不重复插
ensure_active_binding(Q, Id, ContactId, UserId) ->
    case
        Q(
            <<
                "SELECT 1 AS one FROM enterprise_contact_human_binding"
                " WHERE organization_id=$1 AND contact_id=$2 AND NOT binding_retired"
            >>,
            [?ORG, ContactId]
        )
    of
        {ok, [_ | _]} ->
            ok;
        _ ->
            Q(
                <<
                    "INSERT INTO enterprise_contact_human_binding"
                    " (id, organization_id, contact_id, user_id, binding_retired)"
                    " VALUES ($1,$2,$3,$4,false)"
                >>,
                [Id, ?ORG, ContactId, UserId]
            )
    end.

%% 负例夹具：槽位已退役（retired 单向；触发器拒绝复用）
ensure_retired_binding(Q, Id, ContactId, UserId) ->
    case
        Q(
            <<
                "SELECT 1 AS one FROM enterprise_contact_human_binding"
                " WHERE organization_id=$1 AND contact_id=$2 AND binding_retired"
            >>,
            [?ORG, ContactId]
        )
    of
        {ok, [_ | _]} ->
            ok;
        _ ->
            Q(
                <<
                    "INSERT INTO enterprise_contact_human_binding"
                    " (id, organization_id, contact_id, user_id, binding_retired, retired_at,"
                    " retired_reason)"
                    " VALUES ($1,$2,$3,$4,true,CURRENT_TIMESTAMP,'e2e08-fixture-retired')"
                >>,
                [Id, ?ORG, ContactId, UserId]
            )
    end.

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
