-module(enterprise_internal_audit_policy).

-moduledoc "/api/internal/v1/* 写操作（mutation）的逐项审计政策冻结表（INT-BE-03 / INT-API-02B）。".
%%%
% enterprise_internal_audit_policy 是 /api/internal/v1/* 写操作（mutation）
% 的**逐项审计政策冻结表**（INT-BE-03 / 验收 INT-API-02B）。
%
% 覆盖口径：enterprise_internal_routes:routes() 中全部非 GET 操作（42 条 =
% 36 条必审 + 6 条登记豁免）。GET 只读操作天然无审计需求，不进本表；本表与路由表的一致性
% （非 GET 全覆盖、无表外条目）由测试机械比对，任一侧漏登记即红灯。
%
% verdict 两值：
%   required_audit         —— 成功必须落 enterprise_audit_event 审计行
%                             （audit_action / audit_resource_type 冻结）；
%                             审计行与业务写在**同一事务**提交：审计失败
%                             ⇒ 业务整体失败，业务失败 ⇒ 审计行一并回滚。
%   registered_deviation   —— 登记豁免 + 理由（reason 非空），不得静默缺席。
%
% 审计行七字段口径（REQUIRED 条目统一断言）：
%   organization_id（列）/ resource_type + resource_id（列）/ action（列）/
%   actor_user_id + actor_role='enterprise_application'（列）/
%   detail.origin_application_id（application）/ detail.correlation_id
%   （correlation：Idempotency-Key 或请求级随机串）。
%
% 幂等重放政策（冻结条款）：§11 幂等重放命中缓存时**不重执行业务**，因而
% 不产生重复审计行——这是 REQUIRED_AUDIT 条目的通用条款，由幂等矩阵测试
% 逐条证明；INT-14 的重放由 code CAS 一次性消费保证（重放 → resource_not_found
% 拒绝 → 无业务变更 → 无审计行）。INT-44 无幂等重放，每次成功签发新票并新增审计。
%%%

-export([policies/0, verdict/1, required_ids/0, deviation_ids/0, audit_action/1]).

-type verdict() :: required_audit | registered_deviation.

-export_type([verdict/0]).

%%%===================================================================
%%% 冻结政策表（路由表全部 42 条非 GET；REQUIRED 36 + REGISTERED_-
%%% DEVIATION 6 —— R09 升格 INT-52/54/55；余含 BE10 BE11 欠账 GI-31/INT-56）
%%%===================================================================

%% @doc 逐项审计政策（42 条；顺序无关，测试按 id 比对）。
-spec policies() -> [map(), ...].
policies() ->
    [
        #{
            id => <<"INT-66">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/announcements/{announcement_id}">>,
            verdict => required_audit,
            audit_action => <<"announcement.delivery.decided">>,
            audit_resource_type => <<"enterprise_announcement">>,
            reason => <<"System announcement delivery outcomes are audited per target">>
        },
        #{
            id => <<"INT-65">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}/members/governance">>,
            verdict => required_audit,
            audit_action => <<"workspace.member.governed">>,
            audit_resource_type => <<"workspace">>,
            reason => <<"Workspace membership actions change access to organization resources">>
        },
        #{
            id => <<"INT-49">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/directory/memberships">>,
            verdict => required_audit,
            audit_action => <<"directory.member_status_changed">>,
            audit_resource_type => <<"organization_member">>,
            reason => <<"Source-owned membership suspension and restore change access">>
        },
        #{
            id => <<"INT-43">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/directory/sync">>,
            verdict => required_audit,
            audit_action => <<"directory.synced">>,
            audit_resource_type => <<"directory_sync">>,
            reason => <<"Directory synchronization changes organization projections">>
        },
        #{
            id => <<"INT-57">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/directory/persons/provision">>,
            verdict => required_audit,
            audit_action => <<"directory.persons_provisioned">>,
            audit_resource_type => <<"directory_provision">>,
            reason => <<"Zero-touch provisioning creates users and grants membership">>
        },
        #{
            id => <<"INT-44">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/oa/login/tickets">>,
            verdict => required_audit,
            audit_action => <<"oa.login_ticket_issued">>,
            audit_resource_type => <<"enterprise_application">>,
            reason => <<"Inbound login proof issuance">>
        },
        %% ---- REQUIRED_AUDIT（基线 16 条）----
        #{
            id => <<"INT-02">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/identity-mappings">>,
            verdict => required_audit,
            audit_action => <<"identity.mapping.bound">>,
            audit_resource_type => <<"enterprise_external_identity">>,
            reason => <<"映射绑定是身份解析真源的状态变更，必须留痕（绑定/重绑覆盖均审计）"/utf8>>
        },
        #{
            id => <<"INT-04">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/groups">>,
            verdict => required_audit,
            audit_action => <<"group.created">>,
            audit_resource_type => <<"group">>,
            reason => <<"建群是群生命周期的起点写操作，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-05">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/groups/{group_id}/members">>,
            verdict => required_audit,
            audit_action => <<"group.members.added">>,
            audit_resource_type => <<"group">>,
            reason => <<"成员集变更是群访问边界变更，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-06">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/groups/{group_id}/members">>,
            verdict => required_audit,
            audit_action => <<"group.members.removed">>,
            audit_resource_type => <<"group">>,
            reason => <<"成员移除影响可见性与消息边界，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-08">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/files/confirm">>,
            verdict => required_audit,
            audit_action => <<"file.confirmed">>,
            audit_resource_type => <<"attachment">>,
            reason => <<"附件转正产生可引用资源（attachment 行 + 留存治理行），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-09">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/messages/direct">>,
            verdict => required_audit,
            audit_action => <<"message.enterprise.accepted">>,
            audit_resource_type => <<"msg_c2c">>,
            reason => <<"OA 代发消息（已有审计：message.enterprise.accepted，同事务）"/utf8>>
        },
        #{
            id => <<"INT-10">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/groups/{group_id}/messages">>,
            verdict => required_audit,
            audit_action => <<"message.enterprise.accepted">>,
            audit_resource_type => <<"msg_c2g">>,
            reason => <<"OA 群发消息（已有审计：message.enterprise.accepted，同事务）"/utf8>>
        },
        #{
            id => <<"INT-11">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/friend-requests">>,
            verdict => required_audit,
            audit_action => <<"friend_request.created">>,
            audit_resource_type => <<"friend_request">>,
            reason => <<"以 Human 名义代发起社交动作，必须留痕（只发起、不代接受）"/utf8>>
        },
        #{
            id => <<"INT-12">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/webhook">>,
            verdict => required_audit,
            audit_action => <<"webhook.configured">>,
            audit_resource_type => <<"enterprise_webhook_config">>,
            reason => <<"Webhook 端点配置/轮换决定后续全部出站投递目标，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-13">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/webhook/deliveries/{delivery_id}/replay">>,
            verdict => required_audit,
            audit_action => <<"webhook.delivery.replayed">>,
            audit_resource_type => <<"bot_delivery">>,
            reason => <<"重放产生新的出站投递行（事件重新外发），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-14">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/oa/sso/exchange">>,
            verdict => required_audit,
            audit_action => <<"oa.sso.exchanged">>,
            audit_resource_type => <<"enterprise_oa_sso">>,
            reason =>
                <<
                    "一次性 code 消费并代用户建立会话，安全敏感必须留痕；"
                    "重放已消费 code 走统一 404 拒绝（无业务变更 → 无审计行），"
                    "幂等由 code CAS 保证，无重复审计可能"/utf8
                >>
        },
        #{
            id => <<"INT-15">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/identity-mappings">>,
            verdict => required_audit,
            audit_action => <<"identity.mapping.revoked">>,
            audit_resource_type => <<"enterprise_external_identity">>,
            reason => <<"撤销映射使 sender/成员解析立即失效，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-19">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/groups/{group_id}">>,
            verdict => required_audit,
            audit_action => <<"group.updated">>,
            audit_resource_type => <<"group">>,
            reason => <<"群元数据（标题/简介）变更必须留痕"/utf8>>
        },
        #{
            id => <<"INT-20">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/groups/{group_id}/members/roles">>,
            verdict => required_audit,
            audit_action => <<"group.member_roles.set">>,
            audit_resource_type => <<"group">>,
            reason => <<"成员角色变更影响权限面（群主角色不可经 OA 变更），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-21">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/groups/{group_id}">>,
            verdict => required_audit,
            audit_action => <<"group.archived">>,
            audit_resource_type => <<"group">>,
            reason => <<"群归档是生命周期终态（不可逆单向门），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-22">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/files/governance">>,
            verdict => required_audit,
            audit_action => <<"file.governance.op">>,
            audit_resource_type => <<"attachment">>,
            reason =>
                <<
                    "留存/hold/purge 是法务治理动作（purge 不可逆），必须留痕；"
                    "audit_action 冻结为 file.governance.op，具体 op 落 detail.op"/utf8
                >>
        },
        #{
            id => <<"INT-32">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/webhook/test-delivery">>,
            verdict => required_audit,
            audit_action => <<"webhook.test_delivered">>,
            audit_resource_type => <<"bot_delivery">>,
            reason =>
                <<
                    "测试投递合成 webhook.ping 出站事件入箱并触发真实外发，"
                    "与 INT-13 重放同等改变投递面，必须留痕"/utf8
                >>
        },
        %% ---- REGISTERED_DEVIATION（6 条）----
        #{
            id => <<"INT-03">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/identity-mappings/resolve">>,
            verdict => registered_deviation,
            audit_action => null,
            audit_resource_type => null,
            reason =>
                <<
                    "只读语义：按入参批量解析已存在映射（POST 仅承载批量入参），"
                    "无任何状态变更；路由注册即 rate_bucket=internal_read"/utf8
                >>
        },
        #{
            id => <<"INT-07">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/files/presign">>,
            verdict => registered_deviation,
            audit_action => null,
            audit_resource_type => null,
            reason =>
                <<
                    "签发计算语义：presign 只产出短期 PUT URL，无业务状态变更；"
                    "pending 登记为 best-effort 软注册（失败不阻断签发，孤儿由"
                    "生命周期回收），审计锚由后续 REQUIRED 的 INT-08 confirm "
                    "（或未 confirm 的对象删除）提供"/utf8
                >>
        },
        #{
            id => <<"INT-16">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/identity-mappings/directory">>,
            verdict => registered_deviation,
            audit_action => null,
            audit_resource_type => null,
            reason =>
                <<
                    "只读语义：映射 cursor 目录分页查询（POST 仅承载游标入参），"
                    "无状态变更；受限分页（无全量导出形态）由 directory 套件钉死"/utf8
                >>
        },
        #{
            id => <<"INT-17">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/directory/users">>,
            verdict => registered_deviation,
            audit_action => null,
            audit_resource_type => null,
            reason =>
                <<
                    "只读语义：成员 cursor 目录分页查询（POST 仅承载游标入参），"
                    "无状态变更；最小字段投影 + 硬上限由 directory 套件钉死"/utf8
                >>
        },
        %% ---- REQUIRED_AUDIT（448b9551/95115377 内部写扩展追加 8 条）----
        #{
            id => <<"INT-35">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/customer-service/seats">>,
            verdict => required_audit,
            audit_action => <<"application.seat.created">>,
            audit_resource_type => <<"customer_service_seat">>,
            reason => <<"坐席开通是配置面状态变更（并发/停用面随之建立），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-36">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/customer-service/seats/{business_identity_id}">>,
            verdict => required_audit,
            audit_action => <<"application.seat.updated">>,
            audit_resource_type => <<"customer_service_seat">>,
            reason => <<"坐席版本校验/并发/停用调整改变投递面，必须留痕（before/after 入事件）"/utf8>>
        },
        #{
            id => <<"INT-37">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/workspaces">>,
            verdict => required_audit,
            audit_action => <<"workspace.create">>,
            audit_resource_type => <<"workspace">>,
            reason => <<"应用侧建 workspace 改变资源拓扑，必须留痕（归属校验/审计/幂等同事务）"/utf8>>
        },
        #{
            id => <<"INT-38">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}">>,
            verdict => required_audit,
            audit_action => <<"workspace.update">>,
            audit_resource_type => <<"workspace">>,
            reason => <<"乐观锁版本更新改变资源状态，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-39">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}">>,
            verdict => required_audit,
            audit_action => <<"workspace.archive">>,
            audit_resource_type => <<"workspace">>,
            reason => <<"软归档是可审计的状态迁移（不做物理删除），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-40">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/channels">>,
            verdict => required_audit,
            audit_action => <<"channel.create">>,
            audit_resource_type => <<"channel">>,
            reason => <<"应用侧建企业频道改变资源拓扑，必须留痕（归属校验/审计/幂等同事务）"/utf8>>
        },
        #{
            id => <<"INT-41">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/channels/{channel_id}">>,
            verdict => required_audit,
            audit_action => <<"channel.update">>,
            audit_resource_type => <<"channel">>,
            reason => <<"乐观锁版本更新改变频道状态，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-42">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/channels/{channel_id}">>,
            verdict => required_audit,
            audit_action => <<"channel.archive">>,
            audit_resource_type => <<"channel">>,
            reason => <<"软归档是可审计的状态迁移（不做物理删除），必须留痕"/utf8>>
        },
        %% ---- V3-23 INT-50 企业频道消息代发（SPEC §5 B3）----
        #{
            id => <<"INT-50">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/channels/{channel_id}/messages">>,
            verdict => required_audit,
            audit_action => <<"message.enterprise.accepted">>,
            audit_resource_type => <<"msg_channel">>,
            reason => <<"OA 频道代发消息（已有审计：message.enterprise.accepted，同事务）"/utf8>>
        },
        #{
            id => <<"INT-51">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/integration/bindings">>,
            verdict => required_audit,
            audit_action => <<"integration_binding_requested">>,
            audit_resource_type => <<"enterprise_integration_org_binding">>,
            reason => <<"Binding creation and its first audit event commit together">>
        },
        %% ---- BE10/BE11 欠账补登记（GI-31 + INT-52/54/55/56）：此前完全
        %% 未登记 → verdict/1 fail-closed（audit_policy_missing → 业务 500）。
        %% 现按**现状如实**登记为 registered_deviation（落地即无审计行），
        %% 零生产行为变化；升格 required_audit 需先补五条审计演练腿
        %% （系统域 SSRF/DNS 门 + 幂等重放 + 投递种子，见
        %% enterprise_internal_audit_http_checks）——动作命名建议镜像
        %% INT-44/12/13/32（sso.login_ticket_issued / webhook.configured /
        %% webhook.delivery.replayed / webhook.test_delivered）。
        #{
            id => <<"GI-31">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/sso/login/tickets">>,
            verdict => registered_deviation,
            audit_action => null,
            audit_resource_type => null,
            reason =>
                <<
                    "BE10 落地即无审计；单次工件自幂等（INT-44 同款）。"
                    "升格 required_audit 前需补演练腿"/utf8
                >>
        },
        #{
            id => <<"INT-52">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/integration/webhook">>,
            %% R09（IMBOY_Internal_API_ROOT）：升格 required_audit——配置/轮换
            %% 决定全部出站目标，configure_system_tx 同事务落审计
            %% （action/resource 与 INT-12 同口径，演练腿见 wiring 审计矩阵）。
            verdict => required_audit,
            audit_action => <<"webhook.configured">>,
            audit_resource_type => <<"enterprise_webhook_config">>,
            reason => <<"Webhook 端点配置/轮换决定后续全部出站投递目标，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-54">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/integration/webhook/deliveries/{delivery_id}/replay">>,
            %% R09：升格 required_audit——重放产生新的出站投递行，必须留痕。
            verdict => required_audit,
            audit_action => <<"webhook.delivery.replayed">>,
            audit_resource_type => <<"bot_delivery">>,
            reason => <<"重放产生新的出站投递行（事件重新外发），必须留痕"/utf8>>
        },
        #{
            id => <<"INT-55">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/integration/webhook/test-delivery">>,
            %% R09：升格 required_audit——合成 webhook.ping 出站入箱，必须留痕。
            verdict => required_audit,
            audit_action => <<"webhook.test_delivered">>,
            audit_resource_type => <<"bot_delivery">>,
            reason => <<"测试投递会触发真实出站 ping，必须留痕"/utf8>>
        },
        #{
            id => <<"INT-56">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/conversations/{conversation_id}/notifications">>,
            verdict => registered_deviation,
            audit_action => null,
            audit_resource_type => null,
            reason =>
                <<
                    "BE11 落地即无审计；system 腿会话通知。升格前需补演练腿"/utf8
                >>
        }
    ].

%%%===================================================================
%%% API
%%%===================================================================

%% @doc 按 operation id 查政策（未登记 → error，fail-closed）。
-spec verdict(binary()) -> verdict().
verdict(Id) ->
    case policy(Id) of
        #{verdict := V} -> V;
        false -> erlang:error({audit_policy_missing, Id})
    end.

%% @doc REQUIRED 条目的 operation id 集合（36 条）。
-spec required_ids() -> [binary()].
required_ids() ->
    [maps:get(id, P) || P <- policies(), maps:get(verdict, P) =:= required_audit].

%% @doc DEVIATION 条目的 operation id 集合（6 条）。
-spec deviation_ids() -> [binary()].
deviation_ids() ->
    [maps:get(id, P) || P <- policies(), maps:get(verdict, P) =:= registered_deviation].

%% @doc REQUIRED 条目冻结的审计 action（DEVIATION → undefined）。
-spec audit_action(binary()) -> binary() | undefined.
audit_action(Id) ->
    case policy(Id) of
        #{verdict := required_audit, audit_action := A} -> A;
        _ -> undefined
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

-spec policy(binary()) -> map() | false.
policy(Id) ->
    case [P || P <- policies(), maps:get(id, P) =:= Id] of
        [P | _] -> P;
        [] -> false
    end.
