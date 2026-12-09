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

结论矩阵：`+86138xxxxxxxx` 端到端走通（现行 APP 全部注册/一键/短信用户 mobile 均为 +86 形）；裸号无现行客户端提交路径（仅历史/外部写入遗留）。

**Provision 设计**：输入接受 `^1[0-9]{10}$` 或 `+861[0-9]{10}` → 统一存 `+86`+11 位；查重顺序 +86 规范形 → 裸号形；双形命中不同账号 → `mobile_ambiguous`；登录闭环测试走真实 HTTP（发码 stub 仅短信通道）→ `POST /passport/login` → 同 user_id 出 token。服务端登录链/Flutter/Web 零修改（证据结论）。

## §2 INT-57 provision（P03/P04）

- 契约：`POST /api/internal/v1/directory/persons/provision`，domain=integration_system，internal_write，idempotency=required，`{"persons":[{external_user_id, mobile}]}`（≤100，精确键）。
- 六态（D-03）：`linked`(A/B/同人同号幂等)/`not_synced`/`invalid`/`link_required`(C)/`conflict`(D mobile_ambiguous、E identity_conflict、F account_unavailable、同人异号 mobile_mismatch)。
- 逐人处理序：格式归一 → source person 校验（active/未 retired，查无=not_synced）→ 已 claim？→ 同人异号 mobile_mismatch / 同人同号幂等；未 claim → 双形查 user：无=B 建号；单命中=C link_required；双命中异账号=D；命中账号不可用=F；claim → 投影 → 审计。
- 整批单事务（D-07）：一个 DB 事务内完成全部校验+写+审计；begin_tx 首登记、complete_tx 同事务回填响应快照；校验类结果=合法 200 items；崩溃=全回滚零残留，原 key 重试=全量重执行（幂等原语保证“不重复建号/绑定/成员/审计”因重执行发生在空集上）。
- 建号：`user_repo:create_tx(#{account=>account_ds:allocate(), nickname=>display_name(源 person), mobile=>+86 形, password=>elib_password:generate(random_token()), source=><<"directory_provision">>, reg_ip=><<>>, reg_cosv=><<"directory_provision">>})`；23505 竞态→重查转 link_required 分支（并发同人由 org 行锁序内串行化，见 §4）。

## §3 role 同源与角色来源模型（P06，E2 门控）

- INT-43 membership spec 增可选 `role`（member|admin；缺省 member；owner→400；**application 域提交 admin→400 显式拒绝**）；持久化 `enterprise_directory_membership_source.role`。
- 结构化归属（D-05）：`organization_member.role_source_kind/role_source_id` + `organization_member_role_grant` 事实账本；规则见 DECISIONS D-05（授予/撤销/转移 (granted_at,source_kind,source_id) 升序/本地优先/恢复不复活本地撤销/Owner 永不动）。
- `project_member_tx` 扩 role-aware：upsert member 行 + 调统一角色投影 helper（org 行锁+CAS）；**本地角色写点清单**（P06 实施时 grep organization_member 的 role UPDATE 逐点枚举）统一挂 `role_source_kind='local'`。
- 存量回填：现有 admin → local（迁移 up 内 UPDATE）。

## §4 幂等与并发（P07）

- 请求级：`Idempotency-Key` required（auth 链 idempotency_gate）；同 key 异 body→409 idempotency_conflict；同 key 同 body 完成后→字节级 replay+`Idempotent-Replayed` 头。
- 批内：整批单事务（D-07）；并发同 key → begin_tx pending/提交边界排队语义（现有实现）；并发同人异 key → org 行锁（lock_source_tx ibs_ 子句→organization FOR NO KEY UPDATE）串行化，后到者看到前者结果走 A/C 态。
- 崩溃恢复测试：批内注入第 N 人失败→整批回滚→断言 user/source_person/organization_member/department_member/grant/audit/幂等行全零残留→原 key 重试→全量成功且终态与单次直跑逐字节一致。

## §5 部门投影（P04）

复用 `pending_projections_tx` → `save_projection` → `project_member_tx`（organization_member upsert/activate）+ `department_members_tx`（reconcile：organization_department_pg delete/insert_member_tx + `enterprise_directory_department_member_source` upsert）；断言含 `projection_status='projected'`。

## §6 INT-58 评估（结论=不新增，D-09）

organization_id：INT-43 响应已给；绑定可读性：G1 修复后 INT-45 自举后即列组织；pending_claim/confirmed/disabled/revoked 区分：INT-45..47 只反映 enabled+未撤销+未过期绑定，pending_claim 组织可读（bootstrap 直插 enabled）；同步/读取/provision 均不依赖 claim 态区分；无不可表达缺口 → 不新增。

## §7 合同机械面（P08 清单）

routes +1（INT-57）；boundary spec+candidate_ids；imboy_router +1 dispatch（唯一 path 42→43）；manifest +1（actor=ibs_，CD-021 顺修 INT-43/45..49 actor）；openapi-internal.yaml +1 $ref + 叶子 yaml（照 sync.yaml：security 四头/x-imboy-*/Idempotency-Key）；`flatten_internal.py` EXPECT 42/57→43/58 + 重导出 bundle + `gen_aggregate.py` + `make contract-export`；release 常量 57→58 / 42→43；wiring 测试钉子（58/43/seq(1,57)/coverage 58+INT-57 真实 HTTP 腿）；audit policy +INT-57（30→31）；README/endpoints 计数。

## §8 测试矩阵（P09）

参数测试（`enterprise_directory_provision_param_http_tests`，~28 例）与端到端（`enterprise_oa_zero_touch_e2e_http_tests`，16 步）清单照任务书 §11；DB 断言七表：user / enterprise_source_person / enterprise_directory_membership_source / organization_member / organization_department_member / enterprise_directory_department_member_source / organization_member_role_grant + 审计 + 幂等行。
