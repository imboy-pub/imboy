# PG30 增量可靠性证据继承审计（2026-12-15）

> 触发：Issue #238 最新对账评论（2026-12-14，`issuecomment-7700041026`）确认 PG30 卡已关闭，
> 但当前 main 的 1800 秒统一停库验收仍为 NOT_RUN；属主需在“为最新 main 重开一次统一窗”与
> “明确接受有限证据并写入台账”之间决定。本审计只做只读分析：不重跑长任务、不改业务开关、
> 不操作生产、不把历史 PASS 冒充最新候选 PASS。
>
> **冻结候选（审计基准，2026-12-15 核对）**
>
> | 仓 | 冻结 SHA | 说明 |
> |---|---|---|
> | Backend | `9ceac174de081dfd3e0f22edac3a5b81bd512911` | `github/main` 与 `origin/main`（gitee）一致；本地 main `2fc08f693` 落后 6 提交，不作为审计基准 |
> | Journal | `44816b9e9b0f1886c710bb12e015f108813d6893` | `include/deps.mk` 钉住；tree `ce4e65153c8476d05a43e4b9fe69236f5f41b708` 与已验收候选 `3ce87164f5bfff3e79ee23a20070c29e0bc7c579` 的 tree 相同（GitHub API + 本地 `git rev-parse` 双核） |
> | Flutter | `afeeb327d77f3e2c3bcf8ac6d30dfe51c3595176` | 当前 main；`git diff --stat 2f2c70e02..afeeb327d -- lib` 为空（5 笔提交均为测试/CI/文档），与真机已验收头 `2f2c70e02` 的 `lib/` 相同 |
>
> **合并后更新（2026-12-15，PR #298 并入 main 后）**：Backend main 已由 `9ceac174d` 前进到
> `3c8712082`（PR #298 squash，`0537503a0` 同树；2026-12-15T00:55:35Z）；Journal pin 改为
> `d8a3e771`（machine v59）；Flutter main 现为 `9c0e3f016`。§1–§9 保留冻结 `9ceac174d` 时的
> 审计内容；合并后的增量、证据继承与台账更新见 **§10**。

## 1. 结论摘要（冻结候选 `9ceac174d`；合并后更新见 §10）

1. **增量规模**：`b0ce7e51c..9ceac174d` 共 **37 个提交、126 个文件**。生产源码只有 **4 笔提交、
   16 个 `src/` 文件（+667/−95）**：`d718a7518`（C2C 动作入口 unowned 终局拒绝）、`ba168648c`
   （#281 账号状态同步吊销租约围栏 + Bot 注册）、`c7b846a99`（#283 企业凭据惰性准入 + 应用/系统消息投递与离线补拉）、
   `9ceac174d`（#297 好友删除被拒时返回错误）。其余 33 笔为测试、CI、脚本、文档、依赖钉版
   （Journal 同树）和 native-shell 渲染器配置更新。
2. **候选级层 5 仍是 NOT_RUN**：历史 30 分钟停库 PASS（`final183227` 1817.1s、`finaljoint200635` 1816.7s）
   全部绑定后端 `b0ce7e51c` + Journal v58；当前 main `9ceac174d` 没有新的停库窗，台账里也没有 `9ceac174d` 条目。
   特别地，`pg30_joint_window_20261213.after_window_commits` 仍写“窗口之后进入候选的运行代码改动只有 d718a7518”，
   对当前 main 已过期：其后又合入了 #281、#283、#297 三笔改 `src/` 的提交。
3. **按路径/故障边界继承的结论**（不是候选级 PASS）：
   - **仍有效（路径级）**：Journal v58 同树；8 腿矩阵中 owned/human 路径（c2c、c2g、read、edit、revoke、revmsg、
     s2c_del、device_ack）、反向 C2C、C2S 停库负例、RTC 冷呼 fail-closed、B 断线 withheld 重放，以及 R1–R8 对账；
     这些路径的源码、协议、迁移、Journal 依赖没有变化，且 diff 对 human/owned 行为保持不变。
   - **必须失效/不得引用**：(a) 任何“当前 main 已有 ≥1800s 统一窗 PASS”的说法；
     (b) `pg30_bot_app_closeout_20261214` 的 Bot/企业 30 分钟窗（候选 `81d08aa62`，早于 #281/#283）作为当前 main
     的企业凭据准入/恢复、账号封禁围栏、应用/系统身份投递的证据——它证明的是旧候选行为，且正好暴露了 #281/#283 修复的缺陷；
     (c) `after_window_commits` 的过期注记。
   - **可定向补验恢复（分支级）**：#281 的账号围栏同步协议与 Bot 注册、#283 的企业惰性准入/路由 stale 重备/
     应用与系统消息在线投递与离线跳过、#297 的好友删除拒绝、`d718a7518` 的 unowned 终局拒绝。它们有对应单元/真 PG/
     真 Ra 用例，但大多不在 per-PR CI 选择里，且没有任何用例覆盖“最新候选在真实停库下的集成行为”。
4. **给属主的建议**：
   - 若目标是“确认这批增量没有可定位的回归、以最低额外成本决定是否放行”：**方案 A（定向回归）足够，不必仅因这 4 笔增量重跑完整 30 分钟统一停库窗**（理由见第 5 节：旧 8 腿窗本身也不覆盖 #281/#283 新路径）。
   - 若发布/对外的口径仍要求“当前 main 有一个同一冻结候选的 ≥1800s 统一窗 PASS”：**定向验证不能替代层 5**，
     必须做方案 B；建议在该窗中补上 #281/#283 的新腿（封禁/解封围栏、企业冷准入与恢复、应用/系统在线与离线），
     否则即使重跑旧 8 腿，也无法覆盖这批改动。

## 2. 已冻结证据层与候选核对

| 层级 | 候选绑定 | 2026-12-15 状态 | 证据 |
|---|---|---|---|
| 冻结候选 | Backend `9ceac174d`；Journal `44816b9e`（tree `ce4e6515`）；Flutter `afeeb327d`（lib=`2f2c70e02`） | 已冻结 | 本报告；`git rev-parse`；GitHub API |
| L1 单元 | `9ceac174d` | 部分有效：per-PR `Backend CI` run `49296486953` success（2026-12-14，12 个 job 中 11 个 success、`DCO check` skipped（push 事件）；含 `Debian 13 compile and core EUnit (OTP 29.2)`、`Compile Gate (OTP 28/29.2)`、Dialyzer、Xref、E2EE Verify 等）。**nightly 全量 EUnit 对 `9ceac174d` 尚未运行**；最近一次 nightly 是 `c7b846a99`（2026-12-14 08:50）且 Full EUnit/REST CT/PG harness/Gradualizer/eqWAlizer 失败，早于 #290/#294/#297 的修复 | `gh run view 49296486953`；`gh run list --workflow nightly.yml` |
| L2 真 WAL 演练 | `9ceac174d` | 同一 Backend CI run 的 `E2EE Verify Gate` 成功，其中包含真实 PG 上的 group collaboration 与 `msg_journal_c2c_worker_pg_tests`、`msg_journal_projector_recovery_pg_tests`（`backend-ci.yml` 步骤 “Run Journal crash recovery and C2C archive replay against migrated PostgreSQL”） | `.github/workflows/backend-ci.yml:830` |
| L3 物理停库（后端+Journal） | `b0ce7e51c` + Journal `3ce87164f` | PASS_WINDOW_WITH_LISTED_CAVEATS，仅绑定旧候选：`final183227` 真实停库 1817.1s | 台账键 `pg30_final_candidate_window_20261213` |
| L4 三腿联合窗 | `b0ce7e51c` + Journal tree `ce4e6515` + Flutter `2f2c70e02` | PASS_WINDOW_WITH_LISTED_CAVEATS，仅绑定旧候选：`finaljoint200635` 真实停库 1816.7s；8 腿 + 反向 C2C + C2S 负例 + RTC + withheld；R1–R8 见台账 | 台账键 `pg30_joint_window_20261213` |
| L5 当前 main 统一 1800s | `9ceac174d` | **NOT_RUN**；台账无条目，Issue #238 对账评论已写明 | `issuecomment-7700041026`；`pg30-status.json` |
| 独立 Bot/企业窗 | `81d08aa62`（早于 #281/#283） | 已做：3240s（20 分钟预老化 + 30 分钟真停库 + 4 分钟恢复），四条发送腿（Bot→A/企业应用→A/企业人类→A/Bot→B）；恢复后企业发送需重新预准入；另有一次 14 分钟补充跑与 QA 节点 4 模块热载围栏协议对照。**不是当前 main 的构建** | 台账键 `pg30_bot_app_closeout_20261214` |
| CI/质量门 | `9ceac174d` | API Contract Gate、Security Scan、Quality Gate、Docs 等 push run 均 success；`9ceac174d` 的下一次 nightly 尚未发生 | GitHub Actions 列表 |

> 审计口径：历史窗口的 PASS 只作为**路径级**证据，不写成候选级层 5 PASS。
> 台账的 8 腿是消息/动作/设备回执路径，不含账号封禁/解封、登出/改密/删设备/拉黑/删好友等租约吊销入口，
> 也不含企业直发（INT-09/INT-10/INT-50）与应用/系统身份消息。

## 3. 增量清单（`b0ce7e51c..9ceac174d`）

### 3.1 生产源码（4 个提交，16 文件，+667/−95）

| 提交 | 文件（行数） | 行为变化 | 可靠性面 |
|---|---|---|---|
| `d718a7518` | `src/msg_journal_c2c_mutation_ingress.erl` (+6/−0) | `submit/7` 对显式仲裁结果 `unowned` 改为终局拒绝 `c2c_mutation_unowned`、`retryable=false`；`unavailable` 仍为可重试 `journal_unavailable`；不改租约查询或 WAL 追加 | 授权/回执/客户端重试；非 WAL 持久化 |
| `ba168648c`（#281） | `src/msg_journal_lease_revoke.erl` (+243/−59)；`src/repo/user_repo.erl` (+52/−1)；`src/ds/user_ds.erl` (+15/−4)；`src/logic/organization_owner_activation_logic.erl` (+10/−1)；`src/adm/adm_user_handler.erl` (+6/−0)；`src/repo/bot_repo.erl` (+5/−2) | 账号状态迁移（封禁 `<=0`、解封、审批注销、硬删、Owner 激活 `0→1`）在写状态的同一个 PG 事务、同账号行锁内同步落 Journal 用户围栏；封禁落 `{Seen+1, revoked}` 并保持，解封恢复 `active` 高一位；围栏落不下则事务回滚（`journal_revocation_unavailable`），管理端返回明确失败。去掉了 CAS 16 次上限，改为 1..32 逐个、之后步长 32 的版本探测（5s 预算）。瞬时吊销（登出/改密/删设备/黑名单/删好友）仍为两阶段尽力而为，但第二阶段 `active` 恢复前必须在账号行锁下确认 PG 账号仍为 active。删除事务在提交前最后一步落围栏。`bot_repo` 退役的明文 `api_token` 列改写 `NULL`（避免第二个 Bot 触发遗留 UNIQUE） | 授权围栏与 PG 事务/持久化边界；管理端/好友/账号状态 API 行为；Bot 注册；无 WAL 消息格式或 Journal 命令语义变化 |
| `c7b846a99`（#283） | `src/msg_journal_enterprise_credential_warm.erl` (+150/−1)；`src/msg_journal_enterprise_credential_reader.erl` (+17/−2)；`src/logic/enterprise_internal_auth.erl` (+20/−0)；`src/msg_journal_enterprise_direct_send.erl` (+33/−4)；`src/msg_journal_enterprise_direct_resource.erl` (+4/−2)；`src/msg_journal_c2c_delivery.erl` (+53/−2)；`src/msg_journal_c2c_offline.erl` (+33/−7) | ① 企业凭据授权新增生产入口 `read_admitted/2`：先读 Journal；`credential_grant_missing`/`credential_grant_stale` 时经 `enterprise_internal_auth:with_unreserved_authority_tx/7` 在同一 PG 事务复核同一签名请求（不预留发送 nonce），发布授权后再读 Journal，以第二次读为准；PG 判 `invalid_credential` 直接拒；Journal 自身失败不进 PG；非 PG 的 `send/4` 仍纯 Journal 读。② 企业发送遇 `enterprise_resource_stale` 时重备路由一次并用同一签名请求重试一次（Ra 在追加前拒绝，nonce 未被消费）。③ `msg_journal_c2c_delivery` 放行 `sender_kind` 为 `application`/`system`（起源键逐键一致性校验；human 分支不变），`notify_recipient/3` 对三类归属都触发在线投递。④ `msg_journal_c2c_offline:read_ref/2` 对投递面返回的 `{error, Reason}` 改为跳过该引用（保持未确认、计数、每页告警一次），页内其他引用继续下发，不再整页 503 | 企业授权/持久化（Journal 优先 + 惰性 PG 事务）；发送 nonce 幂等；应用/系统消息在线投递与离线补拉/最终一致性；无 DB 迁移 |
| `9ceac174d`（#297） | `src/api/friend_handler.erl` (+7/−3)；`src/logic/friend_logic.erl` (+13/−7) | `friend_logic:delete_friend/2` 不再丢弃 `friend_ds:delete/2` 的 `{error,_}`：返回业务错误（`service_unavailable`）且不清理关系缓存；无关系可删仍答成功；handler 用 `elib_response:error/4` 渲染 | 好友关系拒绝围栏/错误回报；不影响消息 WAL/投递/ACK |

### 3.2 依赖、配置、协议、迁移与工具

| 类别 | 变化 | 对 PG30 证据的影响 |
|---|---|---|
| 依赖 | `include/deps.mk` 仅 1 行：`dep_imboy_journal` 从 `3ce87164f` 改为 `44816b9e`；两提交 tree 同为 `ce4e6515`（GitHub API + 本地验证）。`rebar.config`/`rebar.lock`/`erlang.mk`/`Makefile` 无变化 | **无影响**：构造内容与已验收 Journal 相同 |
| 后端配置 | `config/`、`priv/` 0 文件变化；`config/sys.config.example` 无变化 | 服务端运行配置无差异；旧窗配置与当前 main 等价 |
| 部署配置渲染 | `deploy/native-shell/lib/render.sh` (+72/−19)、`CHECKSUMS.sha256`、`deploy/native-shell/tests/run.sh` (+19/−2)：渲染配置新增 Journal 运行项（`journal_lease_ttl_seconds=1800`、`journal_rtc_http_signing_keys`、`journal_native_http_signing_keys`、`projector_callback/ poll/ timeout/ batch_size/ max_partitions_per_poll`、`msg_rate_warn/mute_threshold` 等）与现行限流值；`render_contract` 断言渲染结果与 `config/sys.config.example` 逐项一致 | 只影响 native-shell 生成的部署配置，不影响后端服务端源码；PG30 旧窗没有经过 native-shell 渲染路径。若生产用 native-shell，需跑 `deploy/native-shell/tests/run.sh` 并核对渲染配置 |
| 协议/契约 | `proto/`、`.contract/`、`api/` 无变化；无协议版本变更。行为级可见变化：C2C 动作入口 unowned 回执由可重试改为 `c2c_mutation_unowned` 不可重试；好友删除被拒由“回成功”改为回业务错误（REST spec/suite 同步更新）；管理端封禁失败新增“消息日志不可用，状态未变更”错误文案 | 对已验收的 human 8 腿协议无变更；新增/变化的错误面需客户端/管理端兼容确认；不是 schema 变更 |
| 迁移 | `priv/migrations` 无新增/修改；#283 提交说明明确“没有数据库迁移”；#281 沿用现有列与迁移 70 的 UNIQUE；#297 无迁移 | **无迁移失效风险**；不改变 PG30 迁移/回放证据 |
| 测试/CI/脚本/文档 | 74 个测试文件、4 个 workflow、14 个脚本、14 个文档。`scripts/ci/core-eunit.sh` 增加 `cache_authority_error_tests`、`friend_delete_refused_tests`、BE-01/BE-06 矩阵；新增许可/契约/来源/入口清单治理门；`drill_migrate.escript` 仅恢复可执行位；新增 `be-core-risk-to-test-map.md`、`pg30-status.json` 更新与规则台账 | 不改变运行时行为；但 **#281/#283 的新测试模块大多不在 per-PR `core-eunit.sh` 选择中**，也受 erlang.mk 默认枚举过滤（与 src 同名的 `*_tests` 会被滤掉），必须显式 `EUNIT_MODS` 复跑 |

## 4. 变更 → 停库场景、故障边界与已有测试证据

### 4.1 映射表

| # | 变更（提交/文件） | 对应停库场景与故障边界 | 历史证据映射 | 继承判定 | 可用的定向补验 |
|---|---|---|---|---|---|
| 1 | `d718a7518` `msg_journal_c2c_mutation_ingress` | owned 对的 `read/edit/revoke` 在停库期间照旧走 Journal 路径；无 WAL 代次的对（`unowned`）不是停库特有的失败，PG 正常也会出现；边界是 `unowned`（终局）与 `unavailable`（可重试） | 最终两窗的八腿 `read/edit/revoke` 全部在 owned 路由，未触发 unowned；台账 `pg30_xiaomi_read_rejection_card_20261213` 记录修改只在 unowned 分支、owned/unavailable 不变，并有 QA 节点热载与小米真机 3 条 read 各一次终局拒绝、35 秒零重发的后窗验证 | **owned 8 腿证据有效**；unowned 分支尚无同候选停库证据但不需要停库（行为与 PG 无关） | `test/msg_journal_c2c_mutation_ingress_tests.erl`（三动作 unowned 终局 + unavailable 可重试 + 零租约/WAL 调用） |
| 2 | `ba168648c` #281：`msg_journal_lease_revoke`、`user_repo`、`user_ds`、`adm_user_handler`、`organization_owner_activation_logic`、`bot_repo` | 账号封禁/解封/审批注销/硬删/Owner 激活时 PG 事务与 Journal 用户围栏的原子性（PG 或 Journal 不可用时失败关闭、事务回滚）；瞬时吊销的第二阶段恢复与封禁竞态；Journal 停而 PG 正常时的封禁行为（新增 5s 预算与显式失败）；Bot 注册与退役列 UNIQUE | 最终两窗八腿不含账号封禁/解封/删设备/删好友/注销入口，也不执行任何 `msg_journal_lease_revoke` 业务路径（`revoke` 是消息撤回动作）；`pg30_bot_app_closeout_20261214` 的封禁腿跑在候选 `81d08aa62`（旧协议：封禁返回后轮换才落、CAS 16 次上限；见 `retriage`/`fix`），其后仅用 QA 节点**热载 4 个模块**做短协议对照，未重建当前候选，也未做 30 分钟新窗；Owner 激活路径未热载 | **旧窗不能继承给当前 main 的账号围栏/封禁/解封/删除/Owner 激活路径，必须失效**；旧 Bot/企业窗的封禁腿对当前协议也不再成立 | `msg_journal_lease_revoke_tests`（5 例，含真单节点 Ra 11 腿：轮换/封禁/Journal 停机/重启保持 revoked/解封后新租约 v3/Bot→被封拒）、`msg_journal_lease_revoke_wiring_tests`（20 例）、`user_repo_fence_pg_tests`（9 例真 PG + `journal_fence_fake`）、`bot_ds_tests`、`bot_repo_tests`、`bot_repo_db_tests`、`user_ds_tests`；真实停库集成需扩窗或另做短停 |
| 3 | `c7b846a99` #283①：`msg_journal_enterprise_credential_warm/reader`、`enterprise_internal_auth`、`enterprise_direct_send/resource` | 企业直发/群/频道（INT-09/10/50）在凭证授权缺失/过期/修订漂移时的惰性 PG 准入；停库期间（PG 不可用）授权缺失或过期必须继续 fail-closed，恢复后下一次发送可经 PG 自动重建授权；`enterprise_resource_stale` 只重备重试一次且 nonce 不被准入占用 | 最终两窗（b0ce7e51c）八腿是 C2C/C2G 人类消息动作，不含企业路由；`pg30_bot_app_closeout_20261214` 的候选 81d08aa62 证明了**旧代码**的 503/恢复后需重新预准入行为（并把它列为待修项），这正是 #283 改掉的行为；#283 后的新表未做在线/物理停库实证（台账 `remaining` 明确记录企业群/频道在线实证与修订漂移在线实证未做） | **旧 Bot/企业窗对企业准入/恢复的证据失效**（旧候选、旧缺陷）；当前 main 只有单元/真 WAL 的模块级证据 | `msg_journal_enterprise_direct_intent_tests`（18/18：惰性冷准入不占 nonce、刷新结局、reader 两状态、stale 只重备一次、INT-10/50 同入口）、`msg_journal_c2c_delivery_tests`、引用到改动模块的既有企业套件（其中 `enterprise_internal_auth_domain_dispatch_tests` 17/18、`web_human_ws_tests` 10/11 为 main 既有失败，非本 PR 引入） |
| 4 | `c7b846a99` #283②：`msg_journal_c2c_delivery`、`msg_journal_c2c_offline` | 应用/系统身份消息的在线投递（`sender_kind` 放行 + origin 逐键校验 + `notify_recipient`）；离线补拉遇到投递面不受理的留存事件时跳过该引用、保持未确认、其余引用正常下发（此前整页 503 且该事件永不确认、每页重复失败）；human 事件投递与成功离线补拉路径不变 | 最终两窗的八腿为人类 C2C/C2G，R6b 的 38 条断线补拉是人类消息；`route_shape`/`enterprise_text` 的 human 分支未改、`read_ref` 成功路径未改，因此这些路径证据仍成立。旧 Bot/企业窗（81d08aa62）观察到应用类消息不在线投递（需重进会话）与离线 GET 恒 503（92 次），是新代码要修的缺陷，不能作为新代码的 PASS | **human 在线/离线证据有效**；应用/系统投递与不可投递引用的“跳过不 503”语义没有停库/真机新证据，旧窗不能覆盖 | `msg_journal_c2c_delivery_tests`（含真 WAL 演练追加不可投递事件；已在 per-PR `core-eunit.sh` 且候选 CI 通过）、`msg_journal_c2c_offline_tests`（4/4：不可投递引用跳过且不代确认、其余下发；需显式模块运行）、`msg_journal_enterprise_direct_intent_tests`（应用发送触发 `after_enterprise_append`）；真机渲染/断线补拉未覆盖（PR 自述） |
| 5 | `9ceac174d` #297：`friend_handler`、`friend_logic` | 好友删除在修订围栏权威不可用/没有 `journal_lease_tenant` 时事务回滚、关系未变；以前接口回成功导致客户端本地删除后关系“复活”，现在回业务错误并保留关系缓存 | 不属于 8 腿停库矩阵；任何旧窗未覆盖好友删除；旧行为是 #295 在 nightly 发现、#297 修复；hermetic 5 例已在 per-PR `core-eunit.sh` 且 `9ceac174d` Backend CI 通过；REST CT 在无 Journal 租户节点上的两条 friend case 仍按 commit 自述在 delete 步失败（fixture 环境限制） | **不影响旧窗的消息路径证据**；无需停库窗 | `friend_delete_refused_tests`（5 例，已在候选 CI）、既有 friend 测试与 REST spec/suite 更新 |
| 6 | 依赖 `include/deps.mk`；配置/部署 `deploy/native-shell`；协议/迁移 | Journal pin 换到同树提交；native-shell 渲染器补齐 Journal 运行项和现行限流值；无协议/迁移变化；服务端 `config/` 无变化 | 旧两窗使用 b0ce7e51c + Journal v58（同树）与服务端配置；**没有经过 native-shell 渲染路径**；协议/迁移无变化 | Journal/协议/迁移：**有效**；native-shell 渲染：**旧窗不覆盖**（仅部署配置面） | `bash deploy/native-shell/tests/run.sh`（`render_contract` 已断言与 `config/sys.config.example` 逐项一致），若 native-shell 交付在验收范围内 |

### 4.2 按可靠性维度的结论

- **持久化**：没有 DB 迁移、WAL/Journal 版本、事件信封或序列化变化；Journal 依赖同树。唯一持久化相关改动是 #281 的 PG 状态事务与 Journal 围栏同步
  （更强原子性；Journal 不可用时回滚，管理端显式失败；进程在围栏落地后、PG 提交前崩溃的残留为 fail-closed，台账已列）。这不改变已验收的
  C2C/C2G WAL 提交与 PG 投影路径，但新事务边界本身只有单元/真 PG（fake fence）与真 Ra 演练，没有新停库窗。
- **授权**：#281（账号围栏生命周期与瞬时吊销保护）和 #283（企业冷准入 + PG 复核）都改动授权路径，且都没有在最新候选上做过 30 分钟停库/恢复集成验证；
  旧 Bot/企业窗是旧候选证据，必须失效。停库期间的基本信号（无授权/过期 → fail-closed）设计未变，但“PG 恢复后按需自愈”是 #283 新行为，需定向或短停验证。
- **消息 ACK 与幂等**：owned/human 的 WAL 追加、服务端 ACK、设备回执、同 ID 重放幂等（R4/R6/R8）路径的代码未变；`d718a7518` 只改 unowned 路由的回执
  可重试标志；#283 的 nonce 不预留结论有单测，但“停库期间企业发送/恢复”没有当前候选物理证据。旧窗的 ACK/幂等结论可作路径级继承，
  不能写成当前候选的层 5 结论。
- **最终一致性**：#283 的离线跳过改变了“投递面不受理事件”失败语义（从整页 503 变为跳过并保持未确认），单测证明其余引用照常下发、被跳过引用不被代确认；
  但这不是旧窗 R6b（人类可投递事件 38/38 读回）覆盖的分支，且应用/系统消息端上渲染与真机断线补拉未验证。Journal/projector 本体无变化，
  候选 CI 的真实 PG journal recovery/projector 测试仍通过。

## 5. 两方案对比与建议

### 5.1 方案 A：定向回归验证（推荐先做，最低额外成本）

- **能证明**：
  1. 4 笔增量各自分支的合同：unowned 终局/不可重试、#281 账号围栏同步协议（假围栏 + 真 PG 行锁/回滚/并发/高版本探测 + 真单节点 Ra 11 腿）、
     #283 企业惰性准入/刷新结局/stale 重试一次/应用发送触发投递/离线不可投递引用跳过、#297 好友删除拒绝与缓存保持、Bot 注册 NULL；已有 8 腿中
     owned/human 路径与 Journal v58 同树继续成立；native-shell 渲染配置与 `config/sys.config.example` 一致。
  2. 在 `9ceac174d` 上可得到可复现的本地通过/失败清单（含候选 CI 已经跑的 core EUnit 与真 PG journal recovery/projector 之外，补上 per-PR 未覆盖的模块）。
- **不能证明**：
  - 不能证明任何“当前 main 有 ≥1800s 统一停库 PASS”（层 5 仍 NOT_RUN）；
  - 不能证明 #281 新账号围栏事务、#283 惰性 PG 准入/恢复、应用/系统在线与离线路径在**真实停库-恢复全过程**中的集成行为；
  - 不能证明真机端渲染/离线补拉与 82 轮 × 8 腿 + R1–R8 的候选级对账；
  - 若任何定向用例失败，只能说明该分支失败，不能替属主决定是否豁免。
- **成本**：一次性构建 + 一次性 PG18 容器 + 聚焦 EUnit（分钟级模块，真 Ra drill 约几十秒）；不需要 30 分钟停库、真机或 APK 重建；
  不影响现有主检出与生产。

### 5.2 方案 B：最新候选再跑一次完整 30 分钟统一停库

- **能证明**：在冻结候选 `9ceac174d`（+ Journal 同树；若含真机则 Flutter `afeeb327d`/`2f2c70e02` 同一 `lib/`）上，重新取得层 5 候选级证据：
  预老化 ≥1200s、真实 PG 停库 ≥1800s、恢复后同 ID 幂等、8 腿 + 反向 C2C + C2S 停库负例 + RTC 冷呼 fail-closed + B 断线 withheld 重放、R1–R8 与三端/三方对账；
  若加入新腿，还可覆盖 #281 的封禁/解封围栏与 #283 的企业冷准入恢复/应用系统投递。
- **不能证明 / 仍有风险**：
  - 用**旧的 8 腿驱动**重跑并不能覆盖 #281 的账号围栏、#283 的企业准入/应用系统消息，因为这些腿本来就不在其中；必须扩展窗口动作，
    否则重跑后这些改动仍只能靠定向测试；
  - 历史统一窗原始驱动（`pg30-v47-soak-1800.py` 等）与 `/tmp/pg30-final.stage` 证据目录不在仓库/本机（按台账 `evidence_archive` 约定以台账条目为归档），
    重跑需要重建或找回驱动与隔离环境；若含真机腿还需重建 QA APK（`2f2c70e02` 或 `afeeb327d`，后者 `lib/` 相同）；
  - 一次窗口仍不能替代 Backend+真实 PG 端到端之外的 PR CI 门，也不改变已知遗留（读取语义、Widget 停库、E2EE-in-WAL 等）。
- **成本**：窗口本身约 52 分钟（预老化约 20.8 分钟 + 停库 ≥30 分钟 + 恢复），另加环境/构建/APK 重建、82 轮驱动与对账脚本运行时间；
  需要可停的专用隔离 PG18、隔离 Backend、测试账号/设备与审批窗口；远高于方案 A。

### 5.3 推荐决策

1. **先执行方案 A**（第 6.1 节最小命令集合）。若全绿：这批增量的分支级回归已排除；**不需要仅因这 4 笔提交重跑完整 1800s 统一窗**。
   建议把 `9ceac174d` 记为“增量受限证据 + 层 5 NOT_RUN”，并修正台账中过期的 `after_window_commits` / candidate binding，不改历史 PASS 的候选绑定。
2. **只有当发布/验收口径要求当前 main 必须持有候选级 ≥1800s 统一窗 PASS 时，才安排方案 B**；请在窗口前确定是否扩展新腿（封禁/解封围栏、
   企业冷准入与停库恢复、应用/系统在线与离线），并把方案 A 的结果作为同候选的补充证据绑定。
3. 不采用“把历史 PASS 直接记到 `9ceac174d`”的做法；也不建议用旧 Bot/企业窗的 PASS 覆盖 #281/#283 的当前实现。

## 6. 建议的最小验证命令集合

> 环境前提（两方案通用，均只在本机隔离环境；不碰主检出、不碰共享 dev 库、不操作生产）：
> 在基于冻结候选的临时 worktree 中工作（例：`git worktree add /tmp/imboy-pg30-audit 9ceac174d`）；
> `IMBOYENV=local make test-build`；真实 PG 用例使用一次性 `imboy/pg18:3.7.0-1` 容器（12 个扩展按
> `docs/engineering/engineering-guardrails.md` §3 / `test/common/inttest_marker_db.erl`），
> `escript scripts/ops/migration/drill_migrate.escript up` 到 head，并按该节把测试配置指向一次性端口/口令；
> 不使用共享 4323，不读/不写任何生产配置。以下 `make eunit-local` 只在 `make test-build` 之后、候选 worktree 内运行。

### 6.1 方案 A 最小集合（冻结候选 `9ceac174d`）

```sh
# A0. 候选固定 + 构建（在临时 worktree 中）
git rev-parse HEAD                 # 期望 9ceac174de081dfd3e0f22edac3a5b81bd512911
IMBOYENV=local make test-build

# A1. 免 PG / 真单节点 Ra peer 的改动模块（显式列出，绕开 erlang.mk 默认枚举对同名 *_tests 的过滤）
IMBOYENV=local make eunit-local EUNIT_CONFIG=config/sys EUNIT_USE_RELAY=0 \
  EUNIT_MODS='msg_journal_c2c_mutation_ingress_tests msg_journal_c2c_delivery_tests \
  msg_journal_c2c_offline_tests msg_journal_lease_revoke_wiring_tests \
  msg_journal_lease_revoke_tests msg_journal_enterprise_direct_intent_tests \
  friend_delete_refused_tests'

# A2. 真 PG 的改动模块（需指向一次性 PG18；用户/账号/围栏与 Bot 注册）
IMBOYENV=local make eunit-local EUNIT_CONFIG=config/sys EUNIT_USE_RELAY=0 \
  EUNIT_MODS='user_repo_fence_pg_tests bot_ds_tests bot_repo_tests bot_repo_db_tests user_ds_tests'

# A3. 真 PG + 真 Journal 的崩溃恢复/归档回放（与候选 CI 的 e2ee-verify 同模块）
IMBOYENV=local make eunit-local EUNIT_CONFIG=config/sys EUNIT_USE_RELAY=0 \
  EUNIT_MODS='msg_journal_c2c_worker_pg_tests msg_journal_projector_recovery_pg_tests'

# A4. 候选 per-PR 的非 PG 公共门（已在 run 49296486953 通过，可在候选 worktree 复跑作本地收据）
bash scripts/ci/core-eunit.sh

# A5. 仅当 native-shell 部署在验收范围：渲染器与 config/sys.config.example 的逐项一致性
bash deploy/native-shell/tests/run.sh
```

说明：`msg_journal_lease_revoke_tests` 含真单节点 Ra 的 11 腿演练（不依赖 PG）；`user_repo_fence_pg_tests` 需要真 PG；
`msg_journal_c2c_delivery_tests`/`friend_delete_refused_tests` 已在 `core-eunit.sh` 中，A1 保留显式复跑以绑定同一份证据；
`enterprise_internal_auth_domain_dispatch_tests`（17/18）与 `web_human_ws_tests`（10/11）是台账已归因的 main 既有失败，不要求变绿。

预期（来自 PR/台账，复跑以实际输出为准）：18/18 企业意图、5 例解除围栏测试 + 11 腿 Ra 演练、20 例 wiring、9 例真 PG 围栏、
8/8 Bot DS、19/19 bot_repo、3/3 bot_repo_db、4/4 离线、69/69 identity fixture、5/5 好友拒绝；A2/A3 使用的 PG 容器不共享。

### 6.2 方案 B 最小集合（仅当必须取得当前候选层 5 回执）

```sh
# B0. 冻结三仓并记录候选（写入窗口记录）
git -C <backend> rev-parse HEAD     # 期望 9ceac174de081dfd3e0f22edac3a5b81bd512911
git -C <journal> rev-parse HEAD     # 期望 44816b9e9b0f1886c710bb12e015f108813d6893（tree ce4e6515）
git -C <flutter> rev-parse HEAD     # 2f2c70e02 或 afeeb327d（lib 相同；真机包需重新构建并记录 APK sha256）

# B1. S2C 物理停库窗：按 docs/guides/operations/s2c-pg30.md 的既有命令，先 preflight 再完整跑
#     （专用 PG18 容器 + 隔离 Backend + 合成账号；脚本内部等待 ≥1800s 并负责停/启该容器）
python -u test/acceptance/delivery/s2c/s2c_pg30.py \
  --ws "${IMBOY_TEST_WS:?}" --pg-container "${TEST_PG_CONTAINER:?}" \
  --flutter-root "${FLUTTER_CHECKOUT:?}" --include-for-me --preflight-only
python -u test/acceptance/delivery/s2c/s2c_pg30.py \
  --ws "${IMBOY_TEST_WS:?}" --pg-container "${TEST_PG_CONTAINER:?}" \
  --flutter-root "${FLUTTER_CHECKOUT:?}" --include-for-me \
  | tee "s2c-pg30-$(date -u +%Y%m%dT%H%M%SZ).jsonl"

# B2. C2C 停库/恢复探测：仓库现有外部停库驱动（需先备好隔离 Backend 与合成账号；
#     由演练方/外部脚本按脚本事件停、启专用 PG18；--offline 覆盖恢复后逐设备补拉）
python3 test/acceptance/delivery/c2c_pg_outage.py --ws "${IMBOY_TEST_WS:?}" \
  --seconds 1800 --offline
```

- **注意**：历史 `finaljoint200635`/`final183227` 使用的 82 轮 × 8 腿联合驱动与对账脚本不在仓库内
  （证据路径为 `/tmp/pg30-final.stage`，本机已清，按台账 `evidence_archive` 以台账条目归档）；若要求与旧窗**同口径**的统一 8 腿 + R1–R8，
  需按 `docs/engineering/pg30-handoff.md` 的 T5 流程复用/重建该驱动与对账脚本，并在冻结候选上重新固化证据；
  B1/B2 是仓库内现有的两个窄腿工具，不能单独宣称覆盖旧 8 腿联合窗。
- 若同时要覆盖本审计的 #281/#283 新路径，需在 B 轮窗口额外增加：封禁/解封（检查旧 proof 立即失败与新签发恢复）、
  企业凭据到期/缺失时惰性 PG 准入与 PG 恢复后的自动恢复、应用/系统消息在线投递与断线离线补拉；否则这些分支请以 A1/A2 证据为准。

## 7. 台账更新（已在本分支落实）

按属主“继续当前计划”的指示，本分支在审计提交之后更新了台账与风险映射：在 `docs/engineering/pg30-status.json` 追加独立键
`pg30_incremental_evidence_inheritance_20261215`（不覆盖旧窗），修正 `pg30_joint_window_20261213.after_window_commits`，
并把 `docs/engineering/be-core-risk-to-test-map.md` 的 candidate binding 更新为 `9ceac174d`。新增条目核心字段：

```json
"pg30_incremental_evidence_inheritance_20261215": {
  "status": "INHERITED_PATH_LEVEL__LAYER5_NOT_RUN",
  "candidate": {
    "backend": "9ceac174de081dfd3e0f22edac3a5b81bd512911",
    "journal": "44816b9e9b0f1886c710bb12e015f108813d6893",
    "flutter": "afeeb327d77f3e2c3bcf8ac6d30dfe51c3595176"
  },
  "valid_path_level": "owned/human 8-leg, reverse C2C, C2S negative, RTC cold fail-closed, B withheld replay, R1-R8; Journal tree unchanged",
  "invalidated_or_not_covered": "account ban/unban/delete/owner-activation lease fence (#281); enterprise lazy admission/recovery and app/system online+offline (#283); unowned mutation branch; native-shell render path",
  "targeted_verification": "see docs/engineering/pg30-incremental-evidence-inheritance-20261215.md section 6.1",
  "layer5": "NOT_RUN on 9ceac174d; historical PASS remains bound to b0ce7e51c"
}
```

`pg30_joint_window_20261213.after_window_commits` 已改为列出窗口后进入 main 的运行代码提交
`d718a7518`、`ba168648c`、`c7b846a99`、`9ceac174d`（以及 `include/deps.mk` 同树换钉、native-shell 渲染器更新）。
PR #298 并入 main 后的追加台账更新（新键 `pg30_post_298_main_evidence_20261215`、`after_window_commits` 与
candidate binding 更新）见 §10.5。

## 8. 本审计实际使用的只读证据

- Issue #238 评论：`gh api repos/imboy-pub/imboy/issues/comments/7700041026`。
- 候选与增量：`git fetch github`/`origin`；`git rev-list --count b0ce7e51c..github/main`（37）；`git log --oneline b0ce7e51c..github/main`；
  `git diff --name-status/--numstat b0ce7e51c..github/main`；`git show <commit> -- src/`。
- Journal 树等价：`gh api repos/imboy-pub/imboy-journal/commits/{3ce87164f,44816b9e}` 与本地 `git rev-parse <sha>^{tree}`（均 `ce4e65153c8476d05a43e4b9fe69236f5f41b708`）。
- Flutter：`git diff --stat 2f2c70e02..afeeb327d -- lib`（空）；`git log --oneline 2f2c70e02..afeeb327d`。
- 台账条目（`github/main:docs/engineering/pg30-status.json`）：`pg30_final_candidate_window_20261213`、`pg30_joint_window_20261213`、
  `pg30_bot_app_closeout_20261214`、`pg30_t6_closure_20261213`、`pg30_xiaomi_read_rejection_card_20261213`。
- CI 核对：`gh run view 49296486953`（`9ceac174d` Backend CI，12 jobs success）；`gh run list --workflow nightly.yml`（最近 `c7b846a99` 失败；`9ceac174d` 未跑）。
- 测试与驱动：`scripts/ci/core-eunit.sh`、`.github/workflows/backend-ci.yml`、`test/acceptance/delivery/c2c_pg_outage.py`、
  `test/acceptance/delivery/s2c/s2c_pg30.py`、`docs/guides/operations/s2c-pg30.md`、`docs/engineering/pg30-handoff.md`。
- 本机没有 `/tmp/pg30-final.stage`（旧窗原始日志已不在本机；按 `pg30_t6_closure_20261213.resolutions.evidence_archive` 以台账条目为归档记录）。

## 9. 方案 A 执行结果（2026-12-15，冻结候选 `9ceac174d`）

按第 6.1 节在独立 worktree `/tmp/imboy-pg30-planA`（`9ceac174de081dfd3e0f22edac3a5b81bd512911`）执行；
Journal 依赖重建为 `44816b9e`（`imboy_journal_wal_machine:version() = 58`）；一次性 PG18 容器 `imboy-pg30-audit-pg18`
（`imboy/pg18:3.7.0-1`，127.0.0.1:15433，12 扩展，迁移到 head）。日志在
`~/imboy-pg30-audit-evidence-20261215/`（`plana-build.log`、`plana-migrate.log`、`plana-A1.log` … `plana-A5.log`）。

| 步骤 | 命令/范围 | 结果 |
|---|---|---|
| A0 构建 | `IMBOYENV=local make test-build` | exit 0（约 76 s）；Journal 依赖 `44816b9e` 重建，`version()=58` |
| A1 免 PG / 真 Ra peer | 7 模块：`msg_journal_c2c_mutation_ingress_tests`、`msg_journal_c2c_delivery_tests`、`msg_journal_c2c_offline_tests`、`msg_journal_lease_revoke_wiring_tests`、`msg_journal_lease_revoke_tests`、`msg_journal_enterprise_direct_intent_tests`、`friend_delete_refused_tests` | **All 56 tests passed**（exit 0，47 s）；含真单节点 Ra 11 腿围栏演练与真单节点 Ra C2C 投递演练 |
| A2 真 PG18 | `user_repo_fence_pg_tests`、`bot_ds_tests`、`bot_repo_tests`、`bot_repo_db_tests`、`user_ds_tests` | **All 46 tests passed**（exit 0，37 s） |
| A3 真 PG18 + 真 Journal | `msg_journal_c2c_worker_pg_tests`、`msg_journal_projector_recovery_pg_tests` | **2 tests passed**（exit 0，34 s） |
| A4 候选 per-PR 非 PG 公共门 | `bash scripts/ci/core-eunit.sh` | 本机 **226 passed / 1 failed**：唯一失败 `imboy_cluster_tests:distribution_fragmented_payload_rpc_roundtrip_test_` 在 `net_kernel:connect_node(PeerNode)` 返回 `false`（本机 macOS 分发/主机名环境问题，与增量无关；同一选择在候选 CI run `49296486953` 的 Debian 13 core EUnit 为 **success**） |
| A5 native-shell 渲染契约（可选） | `bash deploy/native-shell/tests/run.sh` | 本机 macOS 19/29：10 个失败全部来自 GNU 工具选项（`chmod --`、`rm --`、`tar --transform`）在 BSD 工具下不支持；非候选行为。候选 CI 的 `Native Shell delivery contracts` 最后一次在最后一次改 `deploy/native-shell` 的 `e718f84be` 上 success，`9ceac174d` 无后续 deploy 变更 |

**结论（方案 A）**：4 笔增量对应的分支级回归（#281 租约围栏同步协议与 Bot 注册、#283 企业冷准入/投递/离线跳过、
#297 好友删除拒绝、`d718a7518` unowned 终局拒绝）在冻结候选的源码上全部通过；配合候选 CI 已通过的 core EUnit 与
真 PG journal recovery/projector 两步，**未发现增量引入的可定位回归**。候选级层 5（最新候选 ≥1800s 统一停库）
仍未运行，本结果按第 5.3 节作为“增量受限证据”，不改变历史 PASS 对 `b0ce7e51c` 的绑定。未操作生产、未加业务开关、
未重跑长任务；一次性 PG18 容器与测试 worktree 为临时环境。

## 10. 合并后更新：PR #298 并入 main `3c8712082`（2026-12-15）

> 性质：本条是 §1–§9 冻结 `9ceac174d` 之后的状态更新；不改写前文的历史结论，也不把
> `cb72e2833` 的场景 A 回执写成 `3c8712082` 的候选级层 5 PASS。

### 10.1 新基准（三仓）

| 仓 | 新基准 SHA | 说明 |
|---|---|---|
| Backend | `3c8712082a8aad42f4b3b4ce4bfcf6a0df484e26` | `github/main`；PR #298 以 squash 合入（2026-12-15T00:55:35Z），树与分支头 `0537503a0` 逐字节一致（`git diff --stat 0537503a0 3c8712082` 为空）；分支相对 `9ceac174d` 共 31 个提交 |
| Journal | pin `d8a3e7711ed7625cafa57a27782909bab2aaa3e0` | `include/deps.mk` 钉住（machine v59：`MAX_LEASE_MS_V2=2040000`，v58 及更早保留 1800000ms）；核对时 Journal main 为 `cef5654`（#16 v59 + #17 v60 容量回收）；v60 策略默认关闭，Backend pin 仍为 v59 |
| Flutter | `9c0e3f0160c2695dc392baba8fa2cbf65b780652` | 当前 main（三远端一致）；较 `afeeb327d` 新增 2 笔：`f9ef31b59`（依赖升级；`lib/` 10 文件 +14/−12：emojiSet 显式全集、评分控件 5.0 只读语义、7 个生成 provider hash）与 `9c0e3f016`（Riverpod 漂移门 CI）；`lib/service` 无变化；`2f2c70e02` 与 `afeeb327d` 的 `lib/` 相同仍成立，但与 `9c0e3f016` 不再相同 |

### 10.2 增量 `9ceac174d..3c8712082`（PR #298）

- 规模：31 提交（squash），67 文件，**+7446/−197**；生产 `src/` **20 文件 +429/−99**；
  无 `priv/migrations`、`proto/`、`.contract/` 变化；`test/` 新增/修改 10 个 EUnit 模块与
  `test/scripts/test_s2c_pg30.py`，以及 `test/acceptance/delivery/pg30acc/**` 等验收驱动；
  新增 `docs/engineering/RELIABILITY_{ACCEPTANCE,AUDIT,FIX_PLAN,GAPS}.md` 与
  `docs/engineering/receipts/pg30acc-{scenario-a,bc-window}-receipt.json`。
- 生产行为分类：
  1. **租约上限与重锚（R3-12 / G10）**：`msg_journal_auth_lease` 的 `RA_PROOF_MS`
     1800000→2040000；`msg_journal_ws_session` 在 attach/心跳/续签成功后调用
     `msg_journal_c2c_lease_cache:reanchor/3`（每会话 peer 索引、≤60s lead 窗口、
     1s 预算、失败保留旧租约、签发仍过围栏不复活撤权）；12 处
     `journal_lease_ttl_seconds` 默认值 1800→2040（另有 3 处新代码直取 2040）；`config/sys.config.example`
     同步改为 2040；`include/deps.mk` 换钉 Journal `d8a3e771`（v59）。
  2. **发送侧会话租约惰性续签（R3-8 / G11）**：`msg_journal_ws_session:send_proof/1`
     与 `renewing_proof/2`——仅当本地租约 `expired` 时按心跳同款路径从 PG 事实重签一次，
     不复活吊销围栏；`group_text_proof/1`、`msg_journal_s2c_delete:session_proof/1`
     改走该路径。
  3. **持久化失败显式化（D1–D4 / R3-10）**：`ai_agent_reply`、`ai_agent_proactive`、
     `ai_agent_group_reply`、`agent_task_observer` 不再吞 `msg_store_ds:stage/9` 或
     `msg_c2g_logic:c2g/3` 的错误（失败打 `ERROR_LOG`、不 enqueue/不推在线，fail-closed）；
     `channel_webhook_repo`/`ds`/`logic`/`handler` 把存储故障与“无此 token”区分开，
     停库期入站返回 **503 `storage_unavailable`**（此前折叠成 404/401）。
  4. **停库窗 VM 重启不自崩（R3-1）**：`msg_store_ds` 的 staging 表校验对
     `{error, no_connection}` 延后 5s 重探，不再让 `msg_store_sup`/`imboy_sup` 连坐拒启；
     迁移产物缺失仍 fail-fast。
  5. **部署面**：`docker-compose.yml` 增加含 Journal readiness 的 healthcheck；
     helm 增加 journal PVC（20Gi，fsGroup 10001）与挂载；native-shell 创建 journal
     数据目录并加入 systemd `ReadWritePaths`，渲染器默认 TTL 2040 并刷新冻结 hash
     （`f15e034b…`）与 `CHECKSUMS.sha256`。
- **未修且如实列为缺口**（`RELIABILITY_GAPS.md`）：G1 E2EE room-key 停库断路（FAIL，
  属主已裁决延后）、G2 冷节点停库窗 WS attach 503（W-1，FAIL）、G3 AI agent 家族未接
  Journal（PARTIAL）、G4–G9、G12 租约墙事件零日志、G14 WS 兜底 `invalid_json`、
  G15 旧式无游标离线补拉 503、G16 webhook 503 约 24s 延迟。`RELIABILITY_ACCEPTANCE.md` §0
  整体结论仍为 **NO**（仅 G10 租约墙已修复并实测通过）。

### 10.3 PR #298 带来的新证据（绑定与边界）

| 证据 | 候选绑定 | 事实 | 对 `3c8712082` 的继承 |
|---|---|---|---|
| 场景 A 第三跑 `window-a-20261214T224946Z` | Backend `cb72e2833` + Journal `d8a3e771`（收据 `candidates` 还记 Flutter `afeeb327d`） | 真实停库 **1800.424s**（1791 采样、最大间隔 1.020s）；删除 6/6 accepted、0 refused；侧车 1960 发送 = 1960 ACK、0 拒绝、0 无应答；无 1013；恢复后 6/6 墓碑 ≤21.871s；引擎 `check_devices` 五设备 PASS。收据 `docs/engineering/receipts/pg30acc-scenario-a-receipt.json`（`candidate_run` / `verdict`）；`RELIABILITY_ACCEPTANCE.md` §3.1 | **路径级继承**：`cb72e2833..0537503a0`（= `3c8712082` 树）仅 5 提交，`src/` 唯一变化是 `channel_webhook_ds.erl` 的 `repo_lookup/1` 等价重构（22 行，行为不变），其余为渲染器 hash、checksums、收据/文档/登记。不是 `3c8712082` 字面候选级回执 |
| 场景 B+C `window-bc-20261214T151230Z` | 分支候选 `997611d2e`（早于租约上限 2040s） | 停库 998s；T+240 VM 重启 94s 恢复；T+634 journal 应用级重启成功；`true_missing=0`、`true_duplicate_same_role=0`、ACK 闭环贯穿停库；W-1 冷节点 attach 503 记为缺口 | **仅路径级参考**（候选早于 `cb72e2833`/`3c8712082`，未在 2040s 租约代码上重跑） |
| webhook 停库探针 `webhook-outage-probe-20261214T221042Z`（R3-10） | 分支候选 `b75ce1c7e` | 24s 短停：PG 正常未知 token 404 → 停库 503 `storage_unavailable`（24.0s）→ 恢复 404（无人工动作） | **路径级**（短停+单路径；`3c8712082` 的 webhook 查找路径与 `cb72e2833` 等价） |
| 契约/单元回归 | 分支 `0537503a0` 的 CI 与本地记录（见 `RELIABILITY_ACCEPTANCE.md` §2、`RELIABILITY_FIX_PLAN.md` 各条目） | 租约 19/19、journal 142/0（v59 lease 17 例：v59 接受 2040000、v58 拒、2040001 拒、Ra 到期、撤权）；webhook DS 真库 12/12（6 新例）、logic 8/8、repo 2/2；be01+msg_store 57/57；`make dialyze-check` GREEN | 模块级；随 `3c8712082` 的 PR CI 继续有效 |

### 10.4 合并后证据判定

- **层 5（`3c8712082` 的统一 ≥1800s 八腿联合窗）仍为 NOT_RUN**：台账无 `3c8712082`
  或 `cb72e2833` 的八腿联合窗条目；第三跑是场景 A（C2C/C2G 文本与三波 S2C 删除 +
  设备腿），**不是**旧 `finaljoint200635` 的 82 轮 × 八腿 + 反向 C2C + C2S 负例 +
  RTC 冷呼 + B withheld + R1–R8，也没有 Flutter 真机。历史联合窗 PASS 仍只绑定
  `b0ce7e51c` + Journal v58。
- **对 `3c8712082` 可成立的表述**：在 `cb72e2833` + Journal `d8a3e771`（与
  `3c8712082` 同 pin、同一批租约/重锚代码、仅差行为等价的 webhook 重构与部署/文档
  提交）上，真实 PG 停库 1800.424s 场景 A 全绿；这是**场景 A 候选级回执，按路径级
  继承到 `3c8712082`**，不能写成 `3c8712082` 的统一八腿层 5 PASS。
- **仍未覆盖（旧结论不变或更新）**：
  - #281 账号封禁/解封/删除/Owner 激活围栏、#283 企业惰性准入/恢复与应用/系统消息
    在线+离线：第三跑不涉及这些路径，仍只有本报告 §9 的 Plan A 模块级证据；
  - 8 腿中第三跑未重演的 `read/edit/revoke/revmsg/反向 C2C/C2S 负例/RTC 冷呼/
    withheld/R1–R8`：旧窗（`b0ce7e51c` + Journal v58）仅作路径级参考；Journal 已从
    v58（`44816b9e`）换到 v59（`d8a3e771`，租约上限变化），`3c8712082` 上没有这些腿的
    新物理停库证据；
  - G1（E2EE room-key）、G2（W-1 冷节点 attach）、G3（AI agent 家族）、G15（旧式离线
    补拉 503）、G16（webhook 503 延迟）等仍由 `RELIABILITY_GAPS.md` 记录，整体验收
    结论仍为 NO；
  - Flutter 腿：真机已验收 `lib/` 为 `2f2c70e02`（= `afeeb327d`）；当前 Flutter main
    `9c0e3f016` 的 10 个 `lib/` 改动属依赖升级 UI/生成层适配（无 `lib/service`），但
    未在新候选上重跑真机联合窗。
- **旧 Bot/企业窗 `pg30_bot_app_closeout_20261214`（`81d08aa62`）仍然失效**（早于
  #281/#283，且 #298 未重跑它覆盖的企业/应用路径）。

### 10.5 台账与风险映射追加更新（已在本分支落实）

- `docs/engineering/pg30-status.json` 追加键 `pg30_post_298_main_evidence_20261215`
  （状态 `SCENARIO_A_1800S_WINDOW_INHERITED_PATH_LEVEL__UNIFIED_LAYER5_NOT_RUN`，
  候选 `3c8712082` / pin `d8a3e771` / Flutter `9c0e3f016`，含 `backend_window_candidate`
  `cb72e2833`、`window_evidence`、`delta_window_to_main`、`layer5` 等）；
  更新 `pg30_joint_window_20261213.after_window_commits` 列入 `3c8712082`（PR #298）。
- `docs/engineering/be-core-risk-to-test-map.md` 的 candidate binding 从 `9ceac174d`
  更新为 `3c8712082`，注明层 5 NOT_RUN 与场景 A 回执的绑定边界。

### 10.6 本条更新使用的只读证据

- `git diff --name-status/--numstat 9ceac174d 3c8712082`；`git log --oneline 9ceac174d..0537503a0`（31）；
  `git diff --stat 0537503a0 3c8712082`（空，树一致）；`git diff --stat cb72e2833 0537503a0 -- src config include`（仅 `channel_webhook_ds.erl` 22 行）。
- `docs/engineering/receipts/pg30acc-scenario-a-receipt.json`（`candidate_run.candidates`、
  `candidate_run.engine`、`verdict`）；`docs/engineering/RELIABILITY_ACCEPTANCE.md` §0/§1/§3/§4/§5；
  `RELIABILITY_GAPS.md`；`RELIABILITY_FIX_PLAN.md`。
- Journal：`git -C imboy-journal merge-base --is-ancestor d8a3e771 cef5654`（真）；
  `git -C imboy-journal log --oneline -3`（`cef5654` #17 v60、`b225dfb` P-4、`2176686` v60）。
- Flutter：`git -C imboyapp log -2 github/main`（`9c0e3f016`、`f9ef31b59`）；
  `git diff --name-status afeeb327d github/main -- lib`（10 文件，均非 `lib/service`）；
  `git diff --stat 2f2c70e02 afeeb327d -- lib`（空）。
- 远端：`gh api repos/imboy-pub/imboy-flutter/commits/main` = `9c0e3f016…`（三远端 main 一致）。
