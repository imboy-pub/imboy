# ARCHITECTURE — OA Zero-Touch V2（V2.1）

## §1 手机号登录闭环（P0-1 定稿依据）

全链证据（file:line 实证，EVD-002）：

| 环节 | 事实 |
|---|---|
| APP 输入 | `PhoneInputWidget` 输出 `_fullMobile = '+86'+输入`（移动端 InternationalPhoneNumberInput isoCode=CN；Web 自绘下拉默认 '+86'）——login_page.dart:465-473、phone_input.dart:78-104、phone_input_mobile.dart:42-62 |
| APP 提交 | `POST /api/v1/passport/login {type:"mobile", account:_fullMobile, code}`（passport_notifier:585-607）；发码同串 `/api/v1/passport/getcode`（:710-718） |
| 服务端入口 | `Account = maps:get(<<"account">>, PostVals, <<>>)` 原串直传，无任何归一化（passport_handler:196/407/444） |
| 查找 | `find_user_by_type(<<"mobile">>, Account)` → `user_ds:lookup(mobile, Account, ?LOGIN_COLUMN)` → `WHERE mobile=$1 LIMIT 1` 逐字节（passport_logic:1237-1239、user_repo:211-219） |
| 验证码 | 发码 `verification_code_ds:save(Account,…)`、消费 `WHERE id=$1` —— 发码/登录必须同串（passport_logic:926/991-992） |
| jverify | 服务端解密裸号后强拼 `+86` 建号/查找（passport_logic:70-72,84-90） |
| Web | 仅账号/邮箱密码链（web_login_page 无 sendCode/PhoneInputWidget；web_human 别名表无 getcode/signup） |
| 短信通道 | yjsms 发送时剥 +86（imboy_sms:17-20,46）、jsms 原样——**验证码行 key=+86 原串** |

结论矩阵：`+86138xxxxxxxx` 端到端走通（现行 APP 全部注册/一键/短信用户 mobile 均为 +86 形；**默认** +86——区号可选属客户端自由度）；裸号存在活跃写入面 `organization_owner_activation_logic`（管理端手机号转移 Owner，:150/:486-490/:514-523 以裸号建号）→ 双形态并存持续增长。

**Provision 设计**：输入接受 `^1[0-9]{10}$` 或 `+861[0-9]{10}` → 统一存 `+86`+11 位；查重顺序 +86 规范形 → 裸号形；双形命中不同账号 → `mobile_ambiguous`；**全部同号/异号判定用归一形比较（统一归到 +86 形再比较）**；登录闭环测试走真实 HTTP（发码 stub 仅短信通道）→ `POST /passport/login` → 同 user_id 出 token。修改面口径（E2-R2-C2）：+86 闭环（B 态/幂等）对服务端登录链、Flutter、Web **零修改**；D-17 消费钩子=加性、失败隔离的显式修改（单列口径）。边界：裸号存量账号在 APP 短信链查无（既有平台形态分裂面，见 D-17）。

## §2 INT-57 provision（P03/P04）

- 契约：`POST /api/internal/v1/directory/persons/provision`，domain=integration_system，internal_write，idempotency=required，`{“persons”:[{external_user_id, mobile}]}`（≤100，精确键）。
- 结局判定序与状态全集见 DECISIONS D-03（11 步判定链：invalid/not_synced/person_unavailable/A 幂等/mobile_mismatch/identity_taken_in_source/identity_conflict/account_unavailable/link_required/B/mobile_ambiguous）。
- **事务序（E2-R2 条件7，与 INT-43 同序）**：`serialize_tx → lock_source_tx(org FOR NO KEY UPDATE) → begin_tx → 逐人判定+写 → complete_tx`——begin 不得先于 org 锁。
- 逐人处理：格式归一 → person 校验（查无=not_synced；removed/retired=person_unavailable）→ 已 claim 分支（归一同号幂等/异号 mobile_mismatch）→ 未 claim 双形查 user（多命中异账号=mobile_ambiguous；谓词不符=account_unavailable；同源他 id 已 claim=identity_taken_in_source；**其余一切单命中（含跨源已 claim）=C+pending-link**——claim 按源隔离合法；查无=B）→ claim → 投影 → 审计；`identity_conflict` 仅作 claim/消费意外失败兜底（非判定分支，E2-R3）。
- 整批单事务（D-07）：校验类结果=合法 200 items；崩溃=全回滚零残留，原 key 重试=空集全量重执行。
- 建号：`user_repo:create_tx(#{account=>account_ds:allocate(), nickname=>display_name(源 person), mobile=>+86 形, password=>elib_password:generate(random_token()), source=><<”directory_provision”>>, reg_ip=><<>>, reg_cosv=><<”directory_provision”>>})`；23505 竞态→重查转 C 分支。

## §2b pending-link 桥（P06 启用，D-17）

- 表 `enterprise_directory_pending_link`（D-16）；**排期（E2-R2-C3）**：P03 的 C 态仅落 `link_required` 状态与指引文案；pending-link 写入与 consume_for_user 消费随 **P06（00000320 建）启用**。
- Provision C 态写/刷新配对（活跃行双键锁 + 原地更新/SEC-03 后两行合并按 `identity_conflict` 逐人结局，仅备料）；消费点=员工**本人短信验证码登录成功**收尾的旁路调用 `enterprise_directory_pending_link_logic:consume_for_user/1`（独立短事务，try/catch，失败仅日志不触登录；**复数语义=消费该 user 全部活跃行**；并发经 pending 行 FOR UPDATE/CAS 门串行）；消费=复核（来源存活=系统 active 且至少一个组织 source enabled、锁定行仍指向本人、person 可 claim、uq 空闲、未过期）→ `claim_tx`+投影+审计 → 标 consumed；过期/不可 claim/冲突的行保留 `consumed_at NULL`（由 `expires_at` 排除，不产生授权效力）。jverify 一键登录/email 验证码登录不挂消费点（D-17.8/SEC-05）。

## §3 role 同源与角色来源模型（P06，E2 复审门控）

- INT-43 membership spec 增可选 `role`（member|admin；缺省 member；owner→400；**application 域提交 admin→400**——校验落点=`sync_tx` 内 validate 后的 Ctx-aware 预检（validate/1 只吃 Body），**不得仅依赖 DB CHECK**）；持久化 `enterprise_directory_membership_source.role`。
- 结构化归属（D-05）+ **13 写点穷尽清单及处置**见 DECISIONS D-05 表（#9 demote_owner_member_tx、#12 owner_activation 无条件降级、#13 owner 同步触发器均逐一钉处置）；防复活不变量=本地降级显式置 `local`；规则细节见 D-05。
- 存量回填：现有 admin → local（迁移 up 内 UPDATE）。

## §4 幂等与并发（P07）

- 请求级：`Idempotency-Key` required（auth 链 idempotency_gate）；同 key 异 body→409 idempotency_conflict；同 key 同 body 完成后→字节级 replay+`Idempotent-Replayed` 头；并发同 key → advisory xact 锁即排队（enterprise_internal_idempotency_repo:304-323 + FOR UPDATE :224"提交边界排队"），`{ok,pending}` 仅异常态。
- 批内：整批单事务（D-07）；事务序=serialize→org 锁→begin→逐人→complete（与 INT-43 同序，E2-R2 条件7）；并发同人异 key → org 行锁串行化。
- 崩溃恢复测试：批内注入第 N 人失败→整批回滚→断言 user/source_person/membership_source/organization_member/department_member/department_source/grant/pending_link/audit/幂等行全零残留→原 key 重试→全量成功且终态与单次直跑逐字节一致。
- **批事务时长实测**（E2-R2 条件7②）：P07 留 ≤100 人批的事务墙钟实测记录（容量口径：预算≠实测，AGENTS.md 纪律）。

## §5 部门投影（P04）

复用 `pending_projections_tx` → `save_projection` → `project_member_tx`（organization_member upsert/activate）+ `department_members_tx`（reconcile：organization_department_pg delete/insert_member_tx + `enterprise_directory_department_member_source` upsert）；断言含 `projection_status='projected'`。

## §6 INT-58 评估（结论=不新增，D-09）

organization_id：INT-43 响应已给；绑定可读性：G1 修复后 INT-45 自举后即列组织；pending_claim/confirmed/disabled/revoked 区分：INT-45..47 只反映 enabled+未撤销+未过期绑定，pending_claim 组织可读（bootstrap 直插 enabled）；同步/读取/provision 均不依赖 claim 态区分；无不可表达缺口 → 不新增。

## §7 合同机械面（P08 清单）

routes +1（INT-57）；boundary spec+candidate_ids；imboy_router +1 dispatch（唯一 path 42→43）；manifest +1（actor=ibs_，CD-021 顺修 INT-43/45..49 actor）；openapi-internal.yaml +1 $ref + 叶子 yaml（照 sync.yaml：security 四头/x-imboy-*/Idempotency-Key）；`flatten_internal.py` EXPECT 42/57→43/58 + 重导出 bundle + `gen_aggregate.py` + `make contract-export`；release 常量 57→58 / 42→43；wiring 测试钉子（58/43/seq(1,57)/coverage 58+INT-57 真实 HTTP 腿）；audit policy +INT-57（30→31）；README/endpoints 计数。

## §8 测试矩阵（P09）

参数测试（`enterprise_directory_provision_param_http_tests`，P09 终态 20 例，含 E2E-R2 新增态：person_unavailable/identity_taken_in_source/mobile_mismatch/pending-link 消费经真实短信登录）与端到端（`enterprise_oa_zero_touch_e2e_http_tests`，E2E-07 = 16 步旅程，步骤与 A-M 验收项映射见 CHECKPOINT CP-8）；DB 断言八表：user / enterprise_source_person / enterprise_directory_membership_source / organization_member / organization_department_member / enterprise_directory_department_member_source / organization_member_role_grant / enterprise_directory_pending_link + 审计 + 幂等行。
