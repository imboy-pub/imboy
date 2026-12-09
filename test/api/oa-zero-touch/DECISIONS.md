# DECISIONS — OA Zero-Touch V2（V2.1 + 属主三补充冻结）

> 状态：E1 冻结。任何修订须在“修订记录”节留痕并说明触发源。

## D-01 管理员策略 B（简报 §2.1 原文冻结）

OA 管理员自动获得 IMBoy 企业 admin；普通员工 member。OA 不允许：指定/转移 Owner、改 `organization.owner_id`、直接确认 Owner 已认领、覆盖本地治理或其他来源角色、借员工字段伪造 Owner/admin。Owner 走既有 pending_claim→claim；`owner_external_user_id` 仅作可信认领证据；`confirmed_owner_user_id` 遵守 ADR-000-13/14，**provision 不写该字段**。

## D-02 新员工自动建号（§2.2）

仅当手机号确认不存在历史 IMBoy 账号时建号：Human account_type（默认 0）、`account_ds:allocate()` 分配 account、`elib_password` 随机不可登录初始密码、有效手机号（+86 规范形，见 D-06）、`user_repo:create_tx` 现有约束内创建、绑定 stable external_user_id（`enterprise_source_person_repo:claim_tx`）、自动投影企业+部门成员、审计、返回 user_id 与状态。原子边界=整批单事务（D-07）；禁止绕过 user_repo 约束；禁止把 external_user_id 当手机号或 user_id。

## D-03 已有账号安全关联六态（§2.3 + 补充冻结 2）

A 同一 OA 身份已绑同一 user → 幂等返回原绑定（`linked`）；
B 手机号不存在 → 自动建号（`linked`）；
C 手机号属于未关联账号 → **不接管**，返回 `link_required`（指引走既有 `/api/v1/oa/login/link` 本人验证 Human 关联，复用 PKCE/confirm_create，不造第二套协议）；
D 裸号与 +86 双形命中**不同**账号 → `conflict mobile_ambiguous`（不随机选）；
E 已关联其他 OA 身份 → 按 `claim_tx` 现有唯一性 → `conflict identity_conflict`（不静默换绑）；
F 退休/禁用账号 → `conflict account_unavailable`（不绕生命周期）。
**补充（冻结 2）**：同 external_user_id 已绑定 user 后再提交**不同** mobile → 不改账号 mobile、不换绑 → `conflict mobile_mismatch`（指引本人验证变更流程）；同人**同**号 → 幂等 `linked`。

## D-04 凭证域权限隔离（补充冻结 1）

INT-43 双域中：**仅 integration_system（ibs_）可授 admin**；application 域 membership 提交 `role=admin` → **400 invalid_request 显式拒绝，不静默降级**；两域一律禁止 owner 语义（出现 owner 角色值 → 400）。真实 HTTP+PG 负向测试钉死：App 域 admin 拒绝、App/ibs_ 均无法触碰 Owner。

## D-05 角色来源模型（结构化，补充冻结 3）

- `organization_member.role`：有效角色投影（权限判定唯一事实源；CHECK owner/admin/member 不变）。
- `organization_member.role_source_kind`：`'local' | 'application' | 'integration_system' | NULL`（CHECK）；`role_source_id`：bigint NULL（local↔NULL；来源形↔NOT NULL）。**结构化双列，不用字符串拼接**。
- 新表 `organization_member_role_grant`：多来源授权**事实账本**（org_id,user_id,role='admin',source_kind,source_id,granted_at,granted_by,revoked_at,revoked_reason；活跃行部分唯一约束）。role_source_* 是投影归属，**不替代** grant 事实。
- 有效角色规则：授予=upsert 活跃 grant + 仅当 role='member' 且归属 NULL/来源形 → role='admin'+归属=该源；已 admin→仅记账。撤销（离职投影 removed/来源停用）=撤本源 grant + 仅当归属=本源时：有其他活跃 grant → 归属转移到 (granted_at, source_kind, source_id) 升序最早者；无 → role='member'+归属 NULL；local 归属一律不动。恢复任职：仅归属 NULL/来源形时由活跃 grant 重导出；local 归属保持。Owner 行永不动（SQL WHERE role<>'owner'）。
- 本地写点纪律：枚举全部本地角色写入/降级入口统一维护 `role_source_kind='local'`——**OA 同步不能复活本地已撤销的 admin**。
- 存量兼容：迁移 up 将现有 role='admin' 回填 `role_source_kind='local',role_source_id=NULL`；down 精确逆。
- 并发：全部有效角色变更在 org 行锁（复用 `organization_repo:find_for_no_key_update_tx` 锁序）+ grant 部分唯一约束 + CAS WHERE（归属匹配才 UPDATE）。

## D-06 手机号 +86 规范形（P0-1 实证定稿）

证据链（两仓只读追查，file:line 存 ARCHITECTURE.md §1）：APP 短信登录/发码/注册恒提交 `+86` 前缀整串（PhoneInputWidget 输入层拼装；Web 只有账号密码链）；服务端 passport_handler→logic→`user_ds:lookup(mobile,…)` 全链**零归一化逐字节匹配**；发码/消费同串绑定；jverify 服务端强拼 +86 建号。

**决策**：Provision 接受裸 `^1[0-9]{10}$` 或 `+861[0-9]{10}` 输入，统一归一存储 `+86`+11 位 → 新建账号在真实 APP 短信登录入口端到端可登录；服务端登录链、Flutter、Web **零修改**（证据结论：对齐写入格式，非预设冻结）。历史双形态查重：先 +86 规范形后裸号形；双形命中不同账号 → D（mobile_ambiguous）；单命中未关联 → C（link_required）。不修改历史用户 mobile。E2E 用真实 HTTP 发码→+86 登录→同 user_id 出 token（短信通道 stub，不 Mock 查找/认证核心）。

## D-07 批量语义：整批单事务原子（补充冻结：先复用现有幂等）

已核 `enterprise_internal_idempotency`：begin/complete 与业务同事务；部分失败=整事务回滚（幂等登记一并回滚），原 key 重试=干净全量重执行。**决策**：整批 ≤100 人单事务原子；逐人校验失败（not_synced/invalid/conflict/link_required）是合法结果非崩溃，照常 200+items 提交；崩溃=零残留。不建人员级幂等账本（P07 若证明整批原子不可行才升级，须 DECISIONS 留痕）。

## D-08 Owner 边界

`confirmed_owner_user_id` 只有既有管理端 confirm 路径写；provision/sync 不新增任何自动写入。Owner 恒 pending_claim 起步；`owner_external_user_id` 仅作 claim_evidence 的既有输入。

## D-09 INT-58 不新增

INT-43 已返 organization_id；G1 修复后 INT-45..47 自举后即可读；绑定失效表现为读失败/404。无不可表达的必要信息 → 不新增（评估全文入 ARCHITECTURE §6）。

## D-10 INT-43 响应不扩

现响应 `{organization_id, synced}` 足以支撑读取+provision 主链；不新增字段。

## D-11 role 纳入 INT-43 同步源（P0-3）

INT-43 membership spec 增**可选** `role`（member|admin；缺省 member；owner/非法→400）。持久化 `enterprise_directory_membership_source.role`（随 00000320）。**仅 ibs_ 可授 admin**（D-04）；App 域 role=admin → 400。旧 OA 不传 → member 全兼容。role 变更=spec 变化=digest 变化=advance 正常演进。Provision **读同步持久化的权威角色**，请求仅 `{persons:[{external_user_id,mobile}]}`（display_name 同理读 source person），杜绝版本冲突。P03-P05 期间先按 member 投影，P06 后自动升级 role-aware。

## D-12 G1 不重做

PR #230 已修（read repo 零 confirmed_owner 条件 + f3 回归在 `enterprise_owner_claim_pg_tests:293`）。P01 仅补 **disabled-binding 拒绝测试**缺口（现仅有 revoked 凭证拒绝用例）。

## D-13 可观测性延后

x-imboy-reason / 503 Retry-After / readyz internal_rate 非建号前置 → P11 后独立评估；不得借错误响应泄露资源存在性。

## D-14 第一轮成果继承 + 门禁

480 例继承不重做；`check_intapi_param_coverage.py` 补强（EXPECTED 57→58、manifest/OpenAPI 参数↔台账↔测试模块实存校验、Case ID 唯一、新 API 自动发现）；核查并接入 quality.yml（P10）；480 vs 476 统计口径留审计注记。

## D-15 CD-021 一并修复

INT-43、INT-45..49 manifest actor 与路由双域不一致 → 以路由为准修 manifest；顺修 routes 表头“31 条”陈旧注释。

## D-16 Migration 00000320（内容冻结，创建被 E2 门控）

`00000320_organization_member_role_source.up/down`：
- up：`ALTER organization_member ADD role_source_kind text NULL CHECK (role_source_kind IN ('local','application','integration_system'))`、`ADD role_source_id bigint NULL`（组合 CHECK：local↔NULL、来源形↔NOT NULL）、`ALTER enterprise_directory_membership_source ADD role text NOT NULL DEFAULT 'member' CHECK (role IN ('member','admin'))`、CREATE `organization_member_role_grant`（+活跃行部分唯一约束+查询索引）、存量 admin 回填 local；
- down：逐项精确逆（DROP grant 表、DROP 三列）。
数据兼容：新增列 NULLABLE/带 DEFAULT，旧代码零感知。并发：grant 唯一约束+org 行锁。回滚安全：down 删列即丢弃新增归属信息，存量行为回 pre-迁移。

## 修订记录

- E1（2026-12-09）：初版 V2.1 冻结（含属主三补充细节）。
