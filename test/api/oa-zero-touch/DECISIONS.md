# DECISIONS — OA Zero-Touch V2（V2.1 + 属主三补充冻结）

> 状态：E1 冻结。任何修订须在“修订记录”节留痕并说明触发源。

## D-01 管理员策略 B（简报 §2.1 原文冻结）

OA 管理员自动获得 IMBoy 企业 admin；普通员工 member。OA 不允许：指定/转移 Owner、改 `organization.owner_id`、直接确认 Owner 已认领、覆盖本地治理或其他来源角色、借员工字段伪造 Owner/admin。Owner 走既有 pending_claim→claim；`owner_external_user_id` 仅作可信认领证据；`confirmed_owner_user_id` 遵守 ADR-000-13/14，**provision 不写该字段**。

## D-02 新员工自动建号（§2.2）

仅当手机号确认不存在历史 IMBoy 账号时建号：Human account_type（默认 0）、`account_ds:allocate()` 分配 account、`elib_password` 随机不可登录初始密码、有效手机号（+86 规范形，见 D-06）、`user_repo:create_tx` 现有约束内创建、绑定 stable external_user_id（`enterprise_source_person_repo:claim_tx`）、自动投影企业+部门成员、审计、返回 user_id 与状态。原子边界=整批单事务（D-07）；禁止绕过 user_repo 约束；禁止把 external_user_id 当手机号或 user_id。

## D-03 已有账号安全关联结局集（§2.3 + 补充冻结 2 + E2-R3 修订）

判定序（逐人，整批事务内）：
1. **`invalid`**：mobile 格式非法/键非法。
2. **`not_synced`**：source person 行**不存在**（须先 INT-43 同步）。
3. **`conflict person_unavailable`**：person 存在但 `status<>'active'` 或 `binding_retired=true`（claim guard 触发器禁止其被 claim，必须干净拒绝）。
4. **`linked`（A）**：已 claim 同一 user 且 mobile **双形归一比较同号** → 幂等（不写 mobile）。
5. **`conflict mobile_mismatch`**（冻结 2）：已 claim 同一 user 但提交 mobile 与现绑 mobile **双形归一比较异号** → 不改账号 mobile、不换绑，指引本人验证变更流程。**比较基准=归一形**（裸 X 与 +86X 视为同号；统一归到 +86 形再比较）。
—— 以下为未 claim 分支（双形查 user）：
6. **`conflict mobile_ambiguous`（D）**：双形命中**不同**账号（不随机选）。
7. **`conflict account_unavailable`（F，谓词钉死）**：命中账号 `account_type<>0 OR status<>1`（与 claim guard 触发器/00000176 同谓词；登录链允许 status=2、claim 不允许——从严）。
8. **`conflict identity_taken_in_source`**：命中账号已被**同源**其他 external_user_id claim（`uq_eesp_source_user`（00000304:55）使二 claim 数据库不可能）→ OA 须修目录（合并身份），不得静默。
9. **`link_required`（C）+ pending-link 桥（D-17）**：**其余一切单命中**——含跨源已 claim 的账号（claim 唯一性**按源隔离**：uq_eesp_source_user 按源空闲，跨源 claim 在消费时经 claim_tx 天然合法；多源并存是本仓既定架构前提，sync_binding_projection_tx 多源绑定投影为证）→ 不接管；写/刷新 pending-link 配对行（OA 断言，仅备料），员工本人短信登录时自动消费→claim+投影；详见 D-17。
10. **`linked`（B）**：双形查无 → 自动建号（D-02）。
11. **`conflict identity_conflict`（E，降级为兜底）**：**非独立判定分支**——仅作 claim_tx/pending-link 消费中意外唯一性失败的兜底捕获（保留状态名与既有语义）。任何合法输入不得在判定序中直达本态（E2-R3 修订：原"他源占用=identity_conflict"系错分类死锁——跨源并存合法）。

## D-04 凭证域权限隔离（补充冻结 1 + E2-R2 条件5 钉校验落点）

INT-43 双域中：**仅 integration_system（ibs_）可授 admin**；application 域 membership 提交 `role=admin` → **400 invalid_request 显式拒绝，不静默降级**；两域一律禁止 owner 语义。**校验落点**：现行 `validate/1`（sync_logic:584-600）只吃 Body 不吃 Ctx——域感知校验放 **`sync_tx` 内 validate 之后、admit/锁之前**的 Ctx-aware 预检（同时可拿 Body 与 `Ctx.source_kind`）；**不得仅依赖 DB CHECK**（23514 会变成静默失败而非 400）。真实 HTTP+PG 负向测试钉死：App 域 admin 拒绝、App/ibs_ 均无法触碰 Owner。

## D-05 角色来源模型（结构化，补充冻结 3）

- `organization_member.role`：有效角色投影（权限判定唯一事实源；CHECK owner/admin/member 不变）。
- `organization_member.role_source_kind`：`'local' | 'application' | 'integration_system' | NULL`（CHECK）；`role_source_id`：bigint NULL（local↔NULL；来源形↔NOT NULL）。**结构化双列，不用字符串拼接**。
- 新表 `organization_member_role_grant`：多来源授权**事实账本**（org_id,user_id,role='admin',source_kind,source_id,granted_at,granted_by,revoked_at,revoked_reason；活跃行部分唯一约束）。role_source_* 是投影归属，**不替代** grant 事实。
- 有效角色规则：授予=upsert 活跃 grant + 仅当 role='member' 且归属 NULL/来源形 → role='admin'+归属=该源；已 admin→仅记账。撤销（离职投影 removed/来源停用）=撤本源 grant + 仅当归属=本源时：有其他活跃 grant → 归属转移到 (granted_at, source_kind, source_id) 升序最早者；无 → role='member'+归属 NULL；local 归属一律不动。恢复任职：仅归属 NULL/来源形时由活跃 grant 重导出；local 归属保持。Owner 行永不动（SQL WHERE role<>'owner'）。
- 本地写点纪律（E2-R2 条件2：**13 写点穷尽枚举，不许推迟到 P06**）：
  | # | 写点 | 处置 |
  |---|---|---|
  | 1 | `organization_member_repo:update_role_tx/`（:178-183，调用方 organization_member_logic:295） | 本地角色变更 → 写 `role_source_kind='local',role_source_id=NULL` |
  | 2 | `activate_tx`/`upsert_active_tx`（:205-219/:162-176，邀请/恢复） | 邀请角色=本地治理 → `local/NULL` |
  | 3 | bootstrap owner upsert（enterprise_directory_source_repo:246） | role='owner' 行豁免（(NULL,NULL) 合法） |
  | 4 | `project_member_tx` member upsert（:549） | **OA 源写点** → P06 改 role-aware，按 D-05 授予规则 |
  | 5 | reactivate 裸 SQL（:566-574，CAS 不改 role） | 安全；恢复后追加 grant 重导出调用 |
  | 6-8 | owner claim 写 owner（enterprise_owner_claim_repo:59,73） | owner 行豁免 |
  | 9 | `demote_owner_member_tx`（同文件 :91，Owner 转移降级 role='admin'） | **必须挂 `local/NULL`**——否则产出永久 NULL 归属 admin 行，按撤销规则任何来源永不可降 |
  | 10-11 | owner member INSERT（organization_admin_logic:523-531） | owner 行豁免 |
  | 12 | `organization_owner_activation_logic:532-539` upsert_member_tx `ON CONFLICT DO UPDATE SET role='member'` 无条件降级 | **必须挂 `local/NULL`**——否则 OA-granted admin 被无归属降级后下一拍被 OA 重授（绕过本地优先） |
  | 13 | 触发器 `fn_organization_owner_member_sync`（00000113:50-69） | owner 同步；产 owner 行豁免 |
  - **防复活不变量**：本地降级到 member 时归属**显式置 `'local'`**（不是 NULL——NULL 归属的 member 行可被来源重授，正是冻结 3 要堵的面）。
- 存量兼容：迁移 up 将现有 role='admin' 回填 `role_source_kind='local',role_source_id=NULL`；down 精确逆。
- 并发：全部有效角色变更在 org 行锁（复用 `organization_repo:find_for_no_key_update_tx` 锁序）+ grant 部分唯一约束 + CAS WHERE（归属匹配才 UPDATE）。

## D-06 手机号 +86 规范形（P0-1 实证定稿）

证据链（两仓只读追查，file:line 存 ARCHITECTURE.md §1）：APP 短信登录/发码/注册恒提交 `+86` 前缀整串（PhoneInputWidget 输入层拼装；Web 只有账号密码链）；服务端 passport_handler→logic→`user_ds:lookup(mobile,…)` 全链**零归一化逐字节匹配**；发码/消费同串绑定；jverify 服务端强拼 +86 建号。

**决策**：Provision 接受裸 `^1[0-9]{10}$` 或 `+861[0-9]{10}` 输入，统一归一存储 `+86`+11 位 → 新建账号在真实 APP 短信登录入口端到端可登录。**修改面口径（E2-R2-C2 收窄）**：+86 闭环（B 态建号/幂等）对服务端登录链、Flutter、Web **零修改**（证据结论：对齐写入格式）；**D-17 消费钩子为加性、失败隔离的显式修改**（登录成功收尾一次旁路调用，不进登录事务），单列口径、不与"零修改"混用。历史双形态查重：先 +86 规范形后裸号形；双形命中不同账号 → D（mobile_ambiguous）。不修改历史用户 mobile。E2E 用真实 HTTP 发码→+86 登录→同 user_id 出 token（短信通道 stub，不 Mock 查找/认证核心）。

**E2-R2 修订（条件1/8）**：①措辞修正——APP **默认**提交 +86（PhoneInputWidget 默认 CN 区号，用户可选他区号），非"恒提交"；②**裸号存在活跃写入面**：`organization_owner_activation_logic.erl:150,486-490,514-523`（管理端手机号转移 Owner）今天即以裸号建号——双形态并存持续增长，非"仅历史遗留"；③明示边界：C 态若命中**裸号存量账号**，该账号在 APP 短信链（恒 +86）查无 → pending-link 无法经短信登录消费（平台既有形态分裂面，非本设计引入；此类员工当前本就无法走 APP 短信链）。双形归一比较规则（裸 X ≡ +86X）同时适用于 D-03 全部同号/异号判定。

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

## D-16 Migration 00000320（内容冻结，创建被 E2 复审门控）

`00000320_organization_member_role_source.up/down`：
- up：`ALTER organization_member ADD role_source_kind text NULL CHECK (role_source_kind IN ('local','application','integration_system'))`、`ADD role_source_id bigint NULL`、组合 CHECK：**`(kind IS NULL AND id IS NULL) OR (kind='local' AND id IS NULL) OR (kind IN ('application','integration_system') AND id IS NOT NULL)`**（(NULL,NULL) 必须合法——owner 行、member 行与未改造旧写点产出全依赖它，E2-R2 条件2③）、`ALTER enterprise_directory_membership_source ADD role text NOT NULL DEFAULT 'member' CHECK (role IN ('member','admin'))`、CREATE `organization_member_role_grant`（+活跃行部分唯一约束+查询索引）、CREATE `enterprise_directory_pending_link`（D-17 桥表：source_kind,source_id,external_user_id,user_id,mobile_canonical,requested_at,expires_at,consumed_at NULL,consume_status；活跃行部分唯一 (source_kind,source_id,external_user_id) WHERE consumed_at IS NULL + (source_kind,source_id,user_id) WHERE consumed_at IS NULL）、存量 admin 回填 local；
- down：逐项精确逆（DROP 两新表、DROP 三列）。
数据兼容：新增列 NULLABLE/带 DEFAULT，旧代码零感知。并发：grant 唯一约束+org 行锁。回滚安全：down 删表删列即丢弃新增归属/配对信息，存量行为回 pre-迁移。

## D-17 C 态域桥：pending-link + 本人短信登录消费（E2-R2 FAIL#7 裁决）

**问题**：现有 `/api/v1/oa/login/link` 的 claim 链是 **application 域专属**（INT-44 票据需 application 域凭证——历史前缀域，字面量已退役；`claim_login_tx`/`login_projections_tx` 均按 App scope）——纯 ibs_ 客户的存量账号员工（C 态）没有任何通道完成 ibs_ person claim → pending 投影永不落地 → 零触对存量账号员工死锁。同源双 external_id 场景 `uq_eesp_source_user` 亦使任何 link 指路必败（→ D-03 新增 `identity_taken_in_source`）。

**裁决（三选一取"域桥接"变体）**：新增 `enterprise_directory_pending_link` 配对账本（D-16）：
1. Provision C 态写配对行（OA 断言 ext_id↔user；**仅备料，零授权效力**），item 返回 `link_required` + 指引"员工用该手机号登录 IMBoy App 即完成关联"。
2. **消费点=员工本人短信登录成功收尾处的一次旁路调用**（`consume_for_user/1`：按 user_id 找活跃 pending-link → 复核 person 仍可 claim/无 uq 冲突 → `claim_tx`+投影+审计 `directory.pending_link_consumed` → 标 consumed）。**短信登录即本人手机号验证**——与 D-06/B 态同一信任强度，且强于"仅凭 OA key+手机号匹配"（多了员工本人的物理占有证明动作）；不造第二套票据协议（无 PKCE/ticket）。
3. **登录事务完整性**：消费为登录成功后的独立短事务旁路（try/catch 包裹，失败仅日志、绝不阻塞/回滚登录、绝不进登录事务）。
4. **安全面**：OA 恶意配对（把 V 的手机号配给 E）的最坏后果=V 登录后被并入 OA 组织+身份映射——与 B 态"可为任意手机号建号入组织"同权限类，未新增特权类；员工短信登录动作提供本人占有证明。`expires_at`（默认 30 天）防陈旧配对；重复 provision 刷新配对。
5. 既有 `/oa/login/link` 不动（App 域协议原样保留）；本桥只服务纯 ibs_ 场景。
6. **消费并发**（E2-R2-C1）：消费事务内对 pending 行 `SELECT ... FOR UPDATE`（或 `UPDATE ... WHERE consumed_at IS NULL` 按返回行数作 CAS 门）；复核+claim+投影+审计+标 consumed 同事务。
7. **消费复数语义**（E2-R2-N2）：`consume_for_user/1` 消费该 user 名下**全部**活跃配对行（逐行独立子流程，单行失败不阻断其余行）。
8. **挂点取舍**（E2-R2-N1）：消费只挂**短信验证码登录**成功收尾；jverify 一键登录同为号码占有证明但**不挂**（配对行保持活跃等下次短信登录消费；如需扩展另立卡留痕）。
9. **刷新机制**：重复 provision 对活跃行 `ON CONFLICT DO UPDATE`（续期 expires_at/改 mobile_canonical），禁 DELETE+INSERT（活跃唯一约束下不造窗口）。

## 修订记录

- E1（2026-12-09）：初版 V2.1 冻结（含属主三补充细节）。
- R2（2026-12-09，E2 首轮 FAIL→修订）：D-03 结局集重构（+person_unavailable/identity_taken_in_source、谓词钉死、双形比较基准）；D-04 校验落点钉死；D-05 十三写点枚举+防复活不变量；D-06 措辞与裸号活跃写入面修正；D-16 CHECK 补 (NULL,NULL) + pending-link 表；新增 D-17 C 态域桥。
- R3（2026-12-09，E2 二轮：D-17 桥结构 PASS；唯一阻塞 R2-1）：D-03 步骤 7"他源占用=identity_conflict"错分类删除——跨源单命中流 C+pending-link（claim 按源隔离合法）；E 降级为兜底捕获；D-17 补 C1 消费并发原语/N2 复数消费/N1 jverify 不挂点/刷新 DO UPDATE；D-06 修改面口径收窄（B 态零修改/D-17 钩子单列）；TASKS C3 排期钉（pending-link 随 P06 启用）。**审查门声明："R2-1 修订落盘后，本审查门可给 PASS"→ E2 PASS 达成**，条件项由 P03/P06 验收核对。
