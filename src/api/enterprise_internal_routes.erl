-module(enterprise_internal_routes).

%%%
% enterprise_internal_routes 是 /api/internal/v1/* 冻结路由注册表
% （EPGZ-02 起，FULL-02/03 扩到 23 条；V2.1 扩到 31 条 = plan §6.1
% INT-01..INT-31 逐字映射）。
%
% 注册表是 internal 面的唯一路由真源：method+path 不在表内一律
% {error, not_found}（上层映射 resource_not_found，fail-closed，
% 不落人类 /api/v1/* 或 /api/adm/* —— INV-2）。
%
% Route map 字段（atom 键）：
%   id            :: <<"INT-XX">>（manifest 路由 ID）
%   method        :: HTTP 方法二进制
%   path          :: 模式二进制（{seg} 为单段占位符，如 {group_id}）
%   rate_bucket   :: internal_read | internal_write | internal_sso
%   idempotency   :: required | not_required | single_use_code（INT-14 豁免）
%   sender_mode   :: none | application | human | application_human
% BE03 增补（双凭证域，ADR-01；缺省即 application，既有 31 条零改动）：
%   domain        :: application | integration_system —— 凭证域门：Ctx.source_kind
%                    （服务端认证产物）必须与路由域一致，错域一律 resource_not_found
%                    （fail-closed，无 oracle）；
%   org_policy    :: binding（缺省）| none —— ibs_ 域 X-Imboy-Organization 的
%                    解析策略：binding=经绑定解析为内部 org（SD-01）；none=仅做
%                    必填/形态校验、跳过绑定解析（org-less 路由，如 BE02 绑定发起）。
%%%

-export([routes/0, match/2, prefix/0]).

-define(PREFIX, <<"/api/internal/v1/">>).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc internal 面路径前缀（manifest allowed_prefix）。
-spec prefix() -> binary().
prefix() ->
    ?PREFIX.

%% @doc 冻结路由表（plan §6.1 INT-01..INT-31 逐行对应；31 unique method+path）。
-spec routes() -> [map(), ...].
routes() ->
    [
        #{
            id => <<"INT-44">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/oa/login/tickets">>,
            rate_bucket => internal_sso,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-01">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/application">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% BE10 GI-31（INT01-FROZEN）：SSO 登录
        %% ticket 签发——单次工件自幂等（INT-44 同款 not_required）；
        %% domain 双域（App/ibs_ 均可提交断言）
        %% （B1-W18 RUN01-CI-SYNC：注释块上移出 #{…} 体，同 INT-53，行为零变更。）
        #{
            id => <<"GI-31">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/sso/login/tickets">>,
            rate_bucket => internal_sso,
            idempotency => not_required,
            sender_mode => none,
            domain => integration_system
        },
        #{
            id => <<"INT-02">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/identity-mappings">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE05（FP-05-4 对照表）：ibs_ 域可绑定/解析/撤销/目录——
            %% 双域翻转（BE08 INT-09/10/50 同款；无 domain 则认证层即拒）。
            domain => integration_system
        },
        #{
            id => <<"INT-03">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/identity-mappings/resolve">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% BE05（FP-05-4 对照表）：ibs_ 域可绑定/解析/撤销/目录——
            %% 双域翻转（BE08 INT-09/10/50 同款；无 domain 则认证层即拒）。
            domain => integration_system
        },
        #{
            id => <<"INT-04">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/groups">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE15-c1（INT01-FROZEN ④ b6）：双域翻转——logic 层 ibs_ 已可用
            %% （BE05SBX a04 实证；org 走 SD-01 绑定解析）；E2E01/02 主链依赖。
            domain => integration_system
        },
        #{
            id => <<"INT-05">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/groups/{group_id}/members">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE15-c1（INT01-FROZEN ④ b6）：双域翻转（INT-04 同款依据）。
            domain => integration_system
        },
        #{
            id => <<"INT-06">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/groups/{group_id}/members">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE15-c1（INT01-FROZEN ④ b6）：双域翻转（INT-04 同款依据）。
            domain => integration_system
        },
        #{
            id => <<"INT-07">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/files/presign">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-08">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/files/confirm">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-09">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/messages/direct">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => application_human,
            %% BE08（F-1 硬缺口，A0 冻结裁定）：双域翻转——无 domain 键时
            %% route_domain_allows 缺省 application，ibs_ 凭证在认证层即拒。
            %% 先例 INT-43/45-49（routes :421-475）。system 态进一步由 logic
            %% system_sender 的 system_source_required 收口（App 凭证可用
            %% application/human 态，system 态 fail-closed）。
            domain => integration_system
        },
        #{
            id => <<"INT-10">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/groups/{group_id}/messages">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => application_human,
            %% BE08：同 INT-09 双域翻转（F-1）。
            domain => integration_system
        },
        #{
            id => <<"INT-11">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/friend-requests">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => human,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-12">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/webhook">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-13">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/webhook/deliveries/{delivery_id}/replay">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-14">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/oa/sso/exchange">>,
            rate_bucket => internal_sso,
            idempotency => single_use_code,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% ---- FULL-02 新增（A0 接线）。grant 边界规格见
        %%      enterprise_internal_boundary:spec/1，两侧必须逐条一致
        %%      （有测试机械比对）。----
        %% INT-15 撤销 external identity 映射（org scoped）。DELETE 不便带
        %% body 语义，故固定为集合端点 + body 指定 external_user_id。
        #{
            id => <<"INT-15">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/identity-mappings">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE05（FP-05-4 对照表）：ibs_ 域可绑定/解析/撤销/目录——
            %% 双域翻转（BE08 INT-09/10/50 同款；无 domain 则认证层即拒）。
            domain => integration_system
        },
        %% INT-16 映射 cursor directory（受限分页；无全量导出形态）
        #{
            id => <<"INT-16">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/identity-mappings/directory">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% BE05（FP-05-4 对照表）：ibs_ 域可绑定/解析/撤销/目录——
            %% 双域翻转（BE08 INT-09/10/50 同款；无 domain 则认证层即拒）。
            domain => integration_system
        },
        %% INT-17 成员 cursor directory（受限分页）
        #{
            id => <<"INT-17">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/directory/users">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-18 群详情（GET 读操作，rate internal_read）
        #{
            id => <<"INT-18">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/groups/{group_id}">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% T06（ENTERPRISE_48H-RUN1）：双域翻转（INT-04 同款依据）；
            %% ibs_ 读权由 enterprise_group_logic 来源读断言收紧（creator|
            %% manage active 现查，无权 404 同不存在）。
            domain => integration_system
        },
        %% INT-19 群更新
        #{
            id => <<"INT-19">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/groups/{group_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-20 成员角色
        #{
            id => <<"INT-20">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/groups/{group_id}/members/roles">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE15-c1（INT01-FROZEN ④ b6）：双域翻转（INT-04 同款依据）。
            domain => integration_system
        },
        %% INT-21 群归档（DELETE = 归档语义）
        #{
            id => <<"INT-21">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/groups/{group_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-22 附件留存/hold/purge 治理
        #{
            id => <<"INT-22">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/files/governance">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% ---- FULL-03 新增（A0 接线）----
        %% INT-23 投递列表 + 健康度摘要（只读；无 payload——信封键集封闭）
        #{
            id => <<"INT-23">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/webhook/deliveries">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% ---- V2.1 新增资源只读面（plan §6.1 冻结 INT-24..31；A1 只登记
        %%      注册条目，handler 模块（enterprise_workspace_handler /
        %%      enterprise_group_handler 扩展 / enterprise_project_handler /
        %%      enterprise_channel_handler）由 A2 实现后经 A0 接线进
        %%      imboy_router。注册表本身不引用 handler 模块名，编译期无
        %%      依赖；match/2 在 Router 接线前即可对这 8 条做方法/路径/
        %%      scope 求值（认证链负例天然可测，正例待 A2）。----
        %% INT-24 Workspace 列表（只读 keyset；行集被 Grant 覆盖 W 收窄）
        %% T02（ENT48H-RUN1）：双域翻转——logic/repo 链 ibs_ 已可用（org 走
        %% SD-01 绑定解析，enterprise_internal_access_repo 双域 SQL 并排）；
        %% 无 domain 则认证层即拒（BE08 双域翻转先例同款）。
        #{
            id => <<"INT-24">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/workspaces">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            domain => integration_system
        },
        %% INT-25 Workspace 详情（path W 边界；T02 双域翻转，依据同 INT-24）
        #{
            id => <<"INT-25">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            domain => integration_system
        },
        %% INT-26 企业群列表（只读 keyset；App=origin app 归属，ibs_=来源授权行集）
        #{
            id => <<"INT-26">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/groups">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R06（IMBOY_Internal_API_ROOT）：显式授权依赖删除（契约 §5）；
            %% ibs_ 行集 = 绑定 org 全量 active workspace-scope 群（org 域
            %% keyset，与 INT-28 projects 同判）。
            domain => integration_system
        },
        %% INT-27 群成员列表（只读 keyset；group W 边界）
        #{
            id => <<"INT-27">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/groups/{group_id}/members">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% T06（ENTERPRISE_48H-RUN1）：双域翻转；ibs_ 读权断言同 INT-18
            %%（creator|manage active 现查，无权 404 同不存在）。
            domain => integration_system
        },
        %% INT-28 企业项目列表（只读 keyset；W 过滤必填）
        #{
            id => <<"INT-28">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/projects">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-29 项目详情（project W 边界）
        #{
            id => <<"INT-29">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/projects/{project_id}">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-30 工作区频道列表（只读 keyset；scope=workspace AND status=1，W 必填）
        #{
            id => <<"INT-30">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/channels">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-31 频道详情（channel W 边界；status=1 only）
        #{
            id => <<"INT-31">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/channels/{channel_id}">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        %% INT-32 测试投递（v1.1.1 追加）：合成 webhook.ping 事件出站，
        %% 验证集成方回调链路。与 INT-12/13/23 同为 application 自属面。
        #{
            id => <<"INT-32">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/webhook/test-delivery">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-33">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/customer-service/seats">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-34">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/customer-service/seats/{business_identity_id}">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-35">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/customer-service/seats">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-36">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/customer-service/seats/{business_identity_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-37">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/workspaces">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-38">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-39">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-40">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/channels">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-41">>,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/channels/{channel_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-42">>,
            method => <<"DELETE">>,
            path => <<"/api/internal/v1/channels/{channel_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% R04（IMBOY_Internal_API_ROOT）：ib_int_ 域退役，全表唯一凭证域。
            domain => integration_system
        },
        #{
            id => <<"INT-43">>,
            domain => integration_system,
            method => <<"POST">>,
            path => <<"/api/internal/v1/directory/sync">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            %% BE17 (ADR-000-14 F-3): ibs_ branch may admit a genuinely unbound
            %% (system, external org id) so the sync chain can run the
            %% single-tx first-sync bootstrap; usable bindings resolve exactly
            %% like the default binding policy and unusable ones keep the same
            %% boundary denial. App-branch resolution is untouched.
            org_policy => bootstrap
        },
        #{
            id => <<"INT-45">>,
            domain => integration_system,
            method => <<"GET">>,
            path => <<"/api/internal/v1/directory/organizations">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none
        },
        #{
            id => <<"INT-46">>,
            domain => integration_system,
            method => <<"GET">>,
            path => <<"/api/internal/v1/directory/departments">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none
        },
        #{
            id => <<"INT-47">>,
            domain => integration_system,
            method => <<"GET">>,
            path => <<"/api/internal/v1/directory/persons">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none
        },
        #{
            id => <<"INT-48">>,
            domain => integration_system,
            method => <<"GET">>,
            path => <<"/api/internal/v1/directory/memberships">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none
        },
        #{
            id => <<"INT-49">>,
            domain => integration_system,
            method => <<"PATCH">>,
            path => <<"/api/internal/v1/directory/memberships">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none
        },
        %% V3-23 INT-50 企业频道消息代发（SPEC §5 B2）：sender_mode 与
        %% INT-09/10 同构（application / 指定 human）；频道目标校验
        %% （org 内 + scope=workspace + status=1 + ws active）在 logic fail-closed。
        #{
            id => <<"INT-50">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/channels/{channel_id}/messages">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => application_human,
            %% BE08：同 INT-09 双域翻转（F-1）。
            domain => integration_system
        },
        #{
            id => <<"INT-51">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/integration/bindings">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            domain => integration_system,
            %% BE20（A0 三源裁定）：绑定发起=org-less 路由（见头部 org_policy
            %% 注释），首绑无 org 可解析——4e6504a84 将本条连带翻转 binding
            %% 属超范围（INT-51 不属 INT-52..55 family），致首绑死锁 403
            %% organization_boundary_violation（E2E11-c2 B4 FINDING）。
            org_policy => none
        },
        %% ---- BE11（ADR-08 webhook 来源解耦）：INT-52..55 system 腿自服务
        %% 新路径族（INT01-FROZEN；F-4 冻结=新路径族
        %% 不与 INT-12/13/23/32 双 actor 同路径）。domain=integration_system
        %% （INT-51 先例）；幂等 required（upsert/replay/ping 幂等资源）。
        #{
            id => <<"INT-52">>,
            method => <<"PUT">>,
            path => <<"/api/internal/v1/integration/webhook">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            domain => integration_system,
            %% E2E09（A0 拍板，INT01-FROZEN F-6）：自服务配置必然服务某个
            %% org——org_policy=none 为 BE11 草案残留，与 F-6 per (system,org)
            %% 唯一活配置合同冲突；改显式 binding（ibs_ 组织头→Ctx org，
            %% 与 INT-04/05/06 同机制）。
            org_policy => binding
        },
        %% GI-22 编号钉死（BE15-c1 / INT01-FROZEN F-10）：GI-22 为本条
        %% 草案号（同端点两编号），INT01 冻结终号=INT-53，CURSOR-V2 keyset
        %% 方言已随 BE11 落地（logic deliveries_system_tx，system 页族）。
        %% F-10「端点缺」以本条为准销项；GI-22 不再是独立列表面。
        %% （B1-W18 RUN01-CI-SYNC：注释块上移出 #{…} 体，保持
        %% test_api_internal registered_routes() 的 `#{` 后紧跟 id 的
        %% 解析形状，行为零变更。）
        #{
            id => <<"INT-53">>,
            method => <<"GET">>,
            path => <<"/api/internal/v1/integration/webhook/deliveries">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            domain => integration_system,
            %% E2E09（A0 拍板，F-6）：同 INT-52——列表按 (org, system) 双列
            %% 归因过滤，org 上下文必需；none→显式 binding。
            org_policy => binding
        },
        #{
            id => <<"INT-54">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/integration/webhook/deliveries/{delivery_id}/replay">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            domain => integration_system,
            org_policy => binding
        },
        #{
            id => <<"INT-55">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/integration/webhook/test-delivery">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            domain => integration_system,
            org_policy => binding
        },
        %% ---- BE14（ADR-07 最强不变量）：INT-56（INT01-FROZEN；SD-04 O-03——INT-52..55 已被 BE11 占用，草案号改 56）
        %% System 自动通知 CS 会话入口骨架：sender_mode 不设（零身份字段，
        %% Ctx 承载）；display 族禁字段 INV-5 fail-loud（handler 黑名单）；
        %% conversation_id 在路径。门=同事务首条只读谓词（enterprise lane
        %% O-02(b) 只读 repo 直查）。
        #{
            id => <<"INT-56">>,
            method => <<"POST">>,
            path => <<"/api/internal/v1/conversations/{conversation_id}/notifications">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            domain => integration_system,
            org_policy => binding
        },

        %% ---- BE21（OA 免人工接入）：INT-57 目录人员批量开通（ibs_ 域写面；
        %% RUN IMBOY-OA-ZERO-TOUCH-V2。仅 integration_system：App 域不提供
        %% 任意建号面；org 由认证链 org_policy=binding 解析）
        #{
            id => <<"INT-57">>,
            domain => integration_system,
            method => <<"POST">>,
            path => <<"/api/internal/v1/directory/persons/provision">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            org_policy => binding
        },

        %% Plan A — department administrator reconciliation.
        #{
            id => <<"INT-64">>,
            domain => integration_system,
            method => <<"GET">>,
            path => <<"/api/internal/v1/directory/department-admins">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            org_policy => binding
        },
        #{
            id => <<"INT-65">>,
            domain => integration_system,
            method => <<"POST">>,
            path => <<"/api/internal/v1/workspaces/{workspace_id}/members/governance">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            org_policy => binding
        },
        #{
            id => <<"INT-66">>,
            domain => integration_system,
            method => <<"POST">>,
            path => <<"/api/internal/v1/announcements/{announcement_id}">>,
            rate_bucket => internal_write,
            idempotency => required,
            sender_mode => none,
            org_policy => binding
        },
        #{
            id => <<"INT-67">>,
            domain => integration_system,
            method => <<"GET">>,
            path => <<"/api/internal/v1/announcements/{announcement_id}">>,
            rate_bucket => internal_read,
            idempotency => not_required,
            sender_mode => none,
            org_policy => binding
        }
    ].

%% @doc method+path 精确匹配冻结路由表（{seg} 占位符匹配任意非空单段）。
%% 非表内组合一律 {error, not_found}（fail-closed；INV-2：credential
%% 只能进本表路径，本表之外的 /api/v1、/api/adm、/api/open 同样 not_found）。
-spec match(binary(), binary()) -> {ok, map()} | {error, not_found}.
match(Method, Path) when is_binary(Method), is_binary(Path) ->
    Segments = path_segments(Path),
    Matched = [
        Route
     || Route <- routes(),
        maps:get(method, Route) =:= Method,
        pattern_match(path_segments(maps:get(path, Route)), Segments)
    ],
    case Matched of
        [Route | _] -> {ok, Route};
        [] -> {error, not_found}
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

-spec path_segments(binary()) -> [binary()].
path_segments(Path) ->
    [S || S <- binary:split(Path, <<"/">>, [global, trim_all]), S =/= <<>>].

%% {name} 形态段匹配任意非空段；其余段逐字相等。
-spec pattern_match([binary()], [binary()]) -> boolean().
pattern_match([], []) ->
    true;
pattern_match([P | Pt], [S | St]) ->
    case is_placeholder(P) of
        true when S =/= <<>> -> pattern_match(Pt, St);
        false when P =:= S -> pattern_match(Pt, St);
        _ -> false
    end;
pattern_match(_, _) ->
    false.

-spec is_placeholder(binary()) -> boolean().
is_placeholder(<<"{", Rest/binary>>) ->
    case Rest of
        <<"}">> -> false;
        <<Name/binary>> -> binary:part(Name, byte_size(Name) - 1, 1) =:= <<"}">>
    end;
is_placeholder(_) ->
    false.
