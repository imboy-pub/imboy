# 跨仓兼容性检查（P07）

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS` / P07
- 范围：Flutter APP（`/Users/leeyi/project/imboy.pub/imboyapp`，HEAD `eec52b486`）、Web（同 Flutter web 构建 + 后端 `do_web_login*`）、Admin（`/Users/leeyi/project/imboy.pub/imboyadmin`，HEAD `3378601`）
- 方式：只读代码审查；**未运行真机/模拟器、未发真实短信、未开 Web 会话** → 所有运行时结论为 **NOT_TESTED**。
- 纪律：未修改 Flutter/Web/Admin 代码；发现的问题只给证据与最小方案。

---

## 0. 总览

| # | 检查项 | 静态结论 | 运行时 |
|---|---|---|---|
| 1 | +86 手机号格式 | 新账号链路一致；**旧裸号账号有缺口（X-01）** | NOT_TESTED |
| 2 | SMS 验证码发送 | APP 发送 `+86` 完整号码，后端按原值发码 | NOT_TESTED |
| 3 | 手机号验证码登录 | APP 传 `+86`；后端 `mobile` 精确查；新账号一致 | NOT_TESTED |
| 4 | 已有账号关联（C 态） | 服务端完成；APP 无显式 UI/通知（X-03） | NOT_TESTED |
| 5 | pending-link 登录后消费 | APP 手机登录：服务端消费（E2E 已验证）；**Web 手机登录不消费（X-02）** | APP local PASS / Web NOT_TESTED |
| 6 | 登录后企业上下文 | 代码存在（workspace shell/current org store） | NOT_TESTED |
| 7 | 多企业成员切换 | 代码存在（organization picker/switch controller） | NOT_TESTED |
| 8 | 管理员权限展示 | APP 组织成员/角色页存在；依赖服务端 role | NOT_TESTED |
| 9 | Owner pending_claim 展示 | Admin `OwnerClaimPanel` 完整；APP 无此面（ADM-only） | NOT_TESTED |
| 10 | 离职账号体验 | 组织 mine 排除 removed/suspended；个人登录保留 | NOT_TESTED |

---

## 1. +86 手机号格式（X-01）

### 现状

- APP `PhoneInputWidget` 默认国家码 `+86`，回调 `fullNumber = '+86' + local`（`lib/component/ui/phone_input.dart` L78-L103）。
- 登录页把 `_fullMobile`（含 `+86`）作为 `account` 传给 `loginUserByCode('mobile', mobile, code)`，并用于 `sendCode('mobile', _fullMobile, 'login')`（`lib/page/passport/login_page.dart` L307-L319、L467-L488）。
- 后端验证码登录：`find_user_by_type(<<"mobile">>, Account) -> user_ds:lookup(mobile, Account, …)` **精确匹配**（`src/logic/passport_logic.erl` L1237-L1239）；没有裸号回退/规范化。
- OA 开通链：`normalize_mobile` 把裸号/`+86` 统一存 `+86`（INT-57），因此 **OA 新建/关联的新账号与 APP 登录一致**。

### 缺口

- 历史账号若 `user.mobile` 存的是**裸 11 位**（无 `+86`），APP 发送 `+861...` 会查无此人 → 验证码登录失败；而 INT-57 的 C 态判定 `distinct_users_by_mobile` **同时查 `+86` 与裸号**，可能为这类账号写 pending-link，用户却无法用 APP 登录来消费。
- 影响：C 态「已有账号关联」对裸号历史账号不闭环；新账号不受影响。
- 证据：`distinct_users_by_mobile`（`src/logic/enterprise_directory_provision_logic.erl` L231-261）双形查找；`find_user_by_type` 单形精确查找（L1237-1239）；测试 PARAM-016 明确构造「裸号 vs +86 历史账号」两形。

### 最小方案（未实施，需另立任务卡）

1. 后端 `find_user_by_type(<<"mobile">>, <<"+86", Rest/binary>>)` 在 miss 时回退查裸号（`Rest`）；或
2. 数据迁移把历史裸号统一补 `+86`（需唯一性冲突处理）。
3. 补真实 HTTP 登录测试：裸号历史账号 + APP `+86` 登录成功；C 态消费闭环。
- 跨仓：**不需要改 Flutter**（APP 已是 +86 正确形态）。

---

## 2. SMS 验证码发送 / 手机号验证码登录

- APP 发码：`notifier.sendCode('mobile', _fullMobile, 'login')`（`login_page.dart` L485）；后端验证码存储按 account 原值；与登录 account 同值。
- 后端登录：`do_login_by_code` → `find_user_by_type` → 锁定门 → 消费验证码 → 成功；与 PARAM/E2E 的 `send_code`/`login` 链一致。
- 新 OA 账号（mobile=+86）与 APP 发送值一致；**运行时 NOT_TESTED**（未发真实短信）。

---

## 3. 已有账号关联（C 态）与通知（X-03）

- 关联由服务端完成：INT-57 返回 `link_required` → 写 pending-link → 用户 APP 短信登录成功后 `consume_on_login` 自动 claim/投影。
- APP 没有「你已被 X 企业关联」提示/确认页；用户只会看到企业出现在自己的组织列表。
- 与 P03 SEC-10b 同源：是否增加通知/确认是**产品决策**；若增加，涉及 Flutter + 后端事件，需另立跨仓任务。

---

## 4. pending-link 登录后消费：APP vs Web（X-02）

### APP

- 登录页走 `do_login_by_code(Type=mobile, DType=did/binary)`；服务端 `consume_on_login(<<"mobile">>, DType, {ok,_})` 在非 `{web_login,_}` 时消费。
- E2E-07 ⑨-⑯ 与 ROLE-08 已用真实 HTTP 短信登录验证消费链路（local PASS）。

### Web

- Web 登录走 `do_web_login_by_code(Type, Account, Code, Values)` → `do_login_by_code(..., {web_login, Values}, ...)`（`src/logic/passport_logic.erl` L409-L414）。
- 当前 `consume_on_login` **显式跳过** `{web_login,_}`（我们的 P00 等价重构保留了原行为），因此 Web 手机验证码登录成功**不会消费** pending-link。
- 影响：C 态员工若只在 Web 用手机号登录，关联不会发生；需再用 APP 登录一次。
- 判定：这是**行为不一致**，是否修复取决于产品口径。D-17 冻结原文只排除 jverify 一键登录（N1），Web 短信登录同样证明手机号占有；理论上可允许消费。但改动会改变已冻结语义，需 E2/属主确认。
- 最小方案（未实施）：
  1. 允许 `{web_login,_}` 的 mobile 成功结果也调用 `consume_for_user/1`；或
  2. 明确文档「C 态消费仅 APP 短信登录」，并在 OA 联调/用户指引中写明。
- 当前 P04 Runbook 已按「APP 登录」描述（未承诺 Web 消费）。

---

## 5. 登录后企业上下文 / 多企业切换

- 代码证据：
  - `lib/page/workspace_shell/workspace_shell_bootstrap.dart`（`belongsToOrg(shell.organizationId)`）；
  - `workspace_shell_provider.dart`（按 org 过滤 workspaces）；
  - `lib/modules/organization/presentation/organization_switch_controller.dart`、`organization_picker`（`workspace_account_menu.dart` 注释 `/organization/picker`）；
  - `current_organization_store.dart` 持久化当前组织。
- 预期：claim/投影成功后，`/api/v1/organizations/mine` 返回新组织；APP 可切换个人/企业空间。
- 运行时 NOT_TESTED（未真机/未真实数据）。

---

## 6. 管理员权限展示

- APP 组织成员/角色面：`lib/modules/organization/presentation/organization_members_page.dart`、`organization_member_detail_page.dart`、`organization_manage_page.dart`；角色来自服务端 `organization_member.role`。
- 服务端 OA admin 投影为 `role='admin'` + 来源归属；APP 只读展示/治理入口，不感知来源。
- 运行时 NOT_TESTED；需在 UAT #7/#8 验证 admin 能力可见。

---

## 7. Owner pending_claim 展示

- Admin：`src/modules/enterprise_integration/components/OwnerClaimPanel.tsx` 显示 `owner_claim_status`（pending_claim/claimed）、提供 claim/change/transfer；测试 `OwnerClaimPanel.test.tsx` 覆盖 pending/claimed 分支。
- APP：未发现 `pending_claim`/`owner_claim` UI（grep 无命中）；Owner 认领是 ADM 流程（P04 §14），APP 不展示是符合当前设计。
- 若产品要求企业内可见「待认领」提示，需新增 Flutter 面（未实施）。

---

## 8. 离职账号体验

- `organization_api.dart` 注释：`/organizations/mine` 不返回 suspended/removed 成员（L60）；`organization_models.dart` L112-114 同。
- 预期：员工离职后企业从列表消失；个人账号仍可登录（聊个人会话）；重新加入需新邀请/同步恢复。
- 运行时 NOT_TESTED。

---

## 9. 结论与建议

| 结论 | 说明 |
|---|---|
| 新账号 +86 闭环 | APP/后端/INT-57 一致，local PASS（服务端链路） |
| 裸号历史账号 | **X-01 缺口**，影响 C 态闭环；建议后端回退查裸号或数据迁移 |
| Web 登录消费 | **X-02 行为不一致**；建议允许 Web 手机验证码消费或明确 APP-only |
| 通知/同意 | **X-03 产品缺口**（SEC-10b）；需产品决策 |
| 企业上下文/切换/admin/离职 | 代码路径存在，全部运行时 NOT_TESTED |
| Owner pending_claim | Admin 已有；APP 无（ADM-only，符合当前设计） |

> 本文件未修改任何客户端代码；X-01/X-02/X-03 若需修复，必须另立跨仓任务并补真机/真实短信验收，不能用静态审查代替。

## 10. Post-P08 更新（2026-12-09）

- **X-01 已实现**：`user_ds:lookup_mobile_compat/2` + `passport_logic:find_user_by_type/2`；E2E 16 步把历史账号改为裸号存储，APP `+86` 登录成功并消费配对（7/7 PASS）。
- **X-02 已实现（后端）**：`consume_on_login` 不再跳过 `{web_login,_}`；ROLE 套件新增 Web 形态消费断言（10/10 PASS）。**注意**：当前 `web_login_page` 无手机验证码入口（ARCHITECTURE 已记），X-02 为一致性/未来兼容，Web 用户实际仍需 APP 完成 C 态关联。
- **X-03（登录后通知）已实现**：后端迁移 321 + 登录投递 `enterprise_notices`（`5af9f0768`）；APP 登录后弹窗（`imboyapp` 分支 `feat/oa-enterprise-notice-20261209`，`e0b8ad0bc`，“查看企业”跳 `/organization/picker`）。`flutter analyze` 零问题；**真机运行时未验证**。
