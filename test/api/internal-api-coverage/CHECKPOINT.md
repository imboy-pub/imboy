# CHECKPOINT — RUN intapi-cov-20261208T1250Z

> 每轮结束由 A0 更新。格式：时间戳 + 已完成卡 + 当前在途 + 下一步唯一动作。

## 2026-12-09T04:0xZ — CP-14

- DONE: **P05a INT-15+16 15/15 全绿**（EVD-017，净稿首跑）；CASE_CATALOG 221 行零占位；T-08 起步
- IN_PROGRESS: T-08 余 INT-17..23
- 下一步唯一动作: P05b——INT-17..19 或按 params-b 顺次推进；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T03:3xZ — CP-13

- DONE: **P04i INT-14 13/13 全绿（EVD-016）——T-07 全收口：INT-01..14=151 例**（EVD-008..016 九卡）；CASE_CATALOG 206 行零占位；RUN 累计 204 例真 HTTP 绿（P09 system 53 + T-07 App 151）
- IN_PROGRESS: 无在途写入卡
- 下一步唯一动作: **P05——INT-15..23 参数矩阵**（params-b.md 已备；identity 撤销/目录/群详情/ws+channel 读写/webhook 扩面；复用既有骨架+IDEFC-001/002 复现在此组）；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T03:0xZ — CP-12

- DONE: **P04h INT-12+13 App webhook 族 15/15 全绿**（EVD-015；CD-033/034 开+IDEFC-006 候选）；CASE_CATALOG 193 行零占位；T-07 累计 138 例（INT-01..13，仅余 INT-14）
- IN_PROGRESS: T-07 余 INT-14（single_use_code 特殊语义——code 种子链需查 oa_sso code 表）
- 下一步唯一动作: P04i——INT-14 收尾 T-07；随后 P05（INT-15..23）；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T02:1xZ — CP-11

- DONE: **P04g INT-07+08 files 族 19/19 全绿**（EVD-014；**IDEFC-005 CONFIRMED×2：INT-07 status 未知 id→500**）；CASE_CATALOG 178 行零占位；T-07 累计 123 例（INT-01..11 全收，仅余 INT-12/13/14）
- IN_PROGRESS: T-07 余 INT-12（App webhook PUT——需评估 with_public_dns）/13/14（special 语义）
- 下一步唯一动作: P04h——INT-12（复用 INT-52 模式+App 域凭证）或直接进 P05（INT-15..23，模式已熟）；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T01:3xZ — CP-10

- DONE: **P04f INT-04/05/06 群族合并卡 26/26 全绿**（EVD-013；CD-032 开：INT-04 缺 ws=503）；CASE_CATALOG 159 行零占位；T-07 累计 104 例（INT-01..06/09/10/11）
- IN_PROGRESS: T-07 余 INT-07/08（files 族，需 S3 评估）/12（webhook App 族）/13/14；INT-15..32/33..42/43..50 全未动（P05..P08）
- 下一步唯一动作: P04g——INT-07/08 presign/confirm 评估（S3 替身基架=intbe02 garage_mode stub 支持度先核）；或跳 P05 组（INT-15..23）复用既有模式；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T01:0xZ — CP-9

- DONE: **P04e INT-01+INT-02 合并卡 17/17 全绿**（EVD-012；CD-031 开：INT-01 handler 405 死代码/middleware no-oracle 404）；CASE_CATALOG 133 行零占位；T-07 累计 78 例（INT-01/02/03/09/10/11）
- IN_PROGRESS: T-07 余 INT-04..08/12..14；INT-07/12 需 S3/DNS 替身评估
- 下一步唯一动作: P04f——INT-04..08 小卡群（撤绑定目录/query 族）逐卡提交；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T00:2xZ — CP-8

- DONE: **P04d INT-10 group messages 13/13 全绿**（EVD-011）；CASE_CATALOG 116 行零占位；T-07 累计 61 例（INT-03/09/10/11）
- IN_PROGRESS: T-07 余 INT-01/02/04..08/12..14；INT-07/12 需 S3/DNS 替身评估
- 下一步唯一动作: P04e——INT-01/02（application 撤销面）或 INT-04..08 小卡群；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-09T00:0xZ — CP-7

- DONE: **P04c INT-09 messages/direct 参数矩阵 26/26 全绿**（EVD-010；最大写口首卡）；CASE_CATALOG 103 行零占位
- IN_PROGRESS: T-07（P04 组）已收 INT-03(7)+INT-09(26)+INT-11(15)=48 例；余 INT-01/02/04..08/10/12..14 未动
- 下一步唯一动作: P04d——INT-10（group messages，复用 INT-09 body 语义+群边界三真值 sender_not_workspace_member/sender_not_group_member/system_group_scope_denied）；INT-07/12 需 S3/DNS 替身评估；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-08T23:3xZ — CP-6

- DONE: **P04b INT-11 friend-requests 参数矩阵 15/15 全绿**（EVD-009）；CASE_CATALOG v2 重生成+收据列回填（77 行：74 PASS+1 BLOCKED+1 NA+1 IDEFC-003_REPRO，零占位）
- IN_PROGRESS: T-07（P04 组）已收 INT-03(7)+INT-11(15)=22 例；余 INT-01/02/04..10/12..14 未动
- 下一步唯一动作: P04c——INT-09/10（messages direct/group，A1-a 点名 18 场景面最大写口）或 INT-02/04..08 小卡；INT-07/12 需先评估 S3/DNS 替身基架支持；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-08T23:0xZ — CP-5

- DONE: **P04a INT-03 resolve 参数矩阵 7/7 全绿**（EVD-008；App 域参数负例首卡）；INT-54-IDEM-001/PARAM-004 两例补录收据（t12b2_r1.log All 25 passed，先前漏登目录）；CASE_CATALOG 生成器升 v2 合并模式+目录去重修复（HEAD 含 INT-56 六行重复=先前登记缺陷，已修，62 行零占位）
- IN_PROGRESS: T-07（P04 组）仅完成 INT-03 子卡；其余 INT-01/02/04..14 未动
- 下一步唯一动作: P04b——INT-22（org bindings query 参数负例）或 INT-07/09/11/12（App 域，注意 INT-07/12 需 S3/DNS 替身先评估基架支持）；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-08T22:3xZ — CP-4

- DONE: **T-12 全收口**——GI-31 21 绿 + INT-51..55 25 绿（含 T-12b2 INT-54 正例回放）+ INT-56 7 绿 = **53 例 system 腿真 HTTP 测试全绿**（EVD-005/006/007）
- 缺陷/漂移终态: IDEFC-003/CD-025 已 HTTP 实证升 CONFIRMED；IDEFC-004 保持 BLOCKED（呈属主）；CD-024/029/030 已断言实现真值留证
- P09 状态: system 腿 DONE。剩余=P04..P09 App 域参数负例补齐（INT-03/07/09/11/12/22/32 为 A1-d 点名缺口）+ P10 安全专项 + P11 门禁 + P12 终审
- 下一步唯一动作: 任一独立卡可执行——建议 P04a（INT-03/07/22 参数负例，intbe02 基架 App 域凭证直接可用）；写卡前 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-08T22:0xZ — CP-3

- DONE: **T-12b INT-51..55 套件 23/23 全绿**（EVD-006；IDEFC-003 升格 CONFIRMED；CD-029/030 新开）
- system 腿进度：GI-31 ✓ INT-51 ✓ INT-52 ✓ INT-53 ✓ INT-54(参数/幂等门 ✓，正例回放=T-12b2 待 bot_delivery 列名核实) INT-55 ✓ INT-56=T-12c 待做
- 下一步唯一动作: T-12b2+T-12c（INT-54 正例回放 + INT-56 CS 会话夹具）；或 P04 组 HTTP 参数负例缺口——任一独立可执行
## 2026-12-08T21:5xZ — CP-2

- DONE: T-01..04（四路盘点全返回）；T-05 第一批（ENDPOINT_MATRIX/PARAMETER_MATRIX/INVENTORY/CONTRACT_DRIFT CD-001..028+IDEFC-001..004/CASE_CATALOG.tsv 23 行）；**T-12a GI-31 参数矩阵卡全绿**（21 例 EXECUTED_PASS，EVD-005）
- 缺陷实锤: IDEFC-004（GI-31 缺 code_challenge → 500 crash，HTTP 复现+crash report）；IDEFC-001/002/003 仍 CANDIDATE 待 HTTP 复现
- 环境变更: **worktree 迁至 /private/tmp/imboy-intapi-cov**（iCloud 驱逐规避）
- 下一步唯一动作: T-12b（INT-51..55 system 腿参数矩阵，intbe02_sso_support:sys_http/5 已就绪；INT-56 需 CS 会话夹具另立 T-12c）；写卡前先 `git -C /private/tmp/imboy-intapi-cov status` 核现场

## 2026-12-08T13:0xZ — CP-1

- DONE: T-00（P00 全套）；T-06（基架真跑：首轮 5 红/29 绿 → 根因=GAP-04 boot-only scope×夹具缺 boot_install → 夹具修复 → 复跑 **34/34 全绿 MAKE_EXIT=0**；收据 EVD-001）
- IN_PROGRESS: T-01..T-04（A1 只读盘点 Agent 在飞）
- 提交: T-00+T-06 卡 = worktree 分支上独立 commit（见 git log）
- 下一步唯一动作: 等 A1-a..d 返回 → T-05 汇编矩阵文档 + CASE_CATALOG.tsv 骨架

## 2026-12-08T12:5xZ — CP-0

- DONE: T-00（现场恢复 + 57 API 清点 + RUN 建立 + worktree/分支创建 @ cc76d61e4）
- IN_PROGRESS: T-01..T-04（A1 只读盘点 Agent 已派出，并行）
- 环境事实: worktree=/Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov，分支 feat/intapi-cov-20261208T1250Z
- 下一步唯一动作: 等 A1-a..d 返回 → T-05 汇编四份矩阵文档 + CASE_CATALOG.tsv 骨架；并行做 T-06 基架真跑验证。

## EVIDENCE 登记

见 EVIDENCE_INDEX.md（每条含实际命令、退出码、SHA、日志路径）。

## 2026-12-09T04:5xZ — CP-15

- DONE: T-08/P05b 前半（INT-17/18/19 = EVD-018 21 例全绿 r2；CASE_CATALOG 21 行填齐零占位；foreign-ws 403 真值钉死）
- IN_PROGRESS: T-08 余 INT-20..23（params-b.md 顺次：INT-20 member_roles/INT-21 归档/INT-22..23 directory sync 族）
- 提交: 本卡独立 commit（见 git log，test(enterprise/group) 主题）
- 环境事实: PG(4323/Docker 卷) 曾 disk_full(53100)——已清本车道 63 个 disposable 库；`inttest_imboy%` 他车道库未碰
- 下一步唯一动作: P05b 余卡——INT-20..23 参数矩阵（params-b.md :100 起顺次，复用 group/directory 骨架）

## 2026-12-09T05:0xZ — CP-16

- DONE: T-08/P05b 中段（INT-20/21 = EVD-019 21 例全绿 r3；CD-035 新账；CASE_CATALOG 264 行零占位）
- IN_PROGRESS: T-08 余 INT-22/23（params-b.md :100 起两节：INT-22 files/governance 需复用 P04g S3 stub 确认流；INT-23 webhook/deliveries 自家方言分页）
- 提交: 本卡独立 commit（test(enterprise/group) 主题）
- 下一步唯一动作: P05b 尾卡——INT-22+INT-23 参数矩阵（先读 enterprise_asset_param_http_tests.erl S3 stub 配方再写 governance 正例）

## 2026-12-09T05:2xZ — CP-17

- DONE: **T-08 全收口**（INT-15..23=83 例 EXECUTED_PASS，EVD-017..020；尾卡 INT-22/23=EVD-020 26 例 r4 全绿；CD-035/036 两新账；CASE_CATALOG 290 行零占位）
- IN_PROGRESS: T-09/P06 INT-24..32 补齐（params-c.md 顺次；复用既有骨架与真值）
- 提交: 本卡独立 commit（test(enterprise/asset,webhook) 主题）
- 环境真值: enterprise_attachment_retention 受 trg_efapi_attachment_retention_guard 保护（UPDATE 缩短/DELETE 均 23514；测试种过期=DISABLE→UPDATE→ENABLE 还原）
- 下一步唯一动作: P06——INT-24..32 参数矩阵（params-c.md 顺次，先读盘点再复用骨架）

## 2026-12-09T05:4xZ — CP-18

- DONE: T-09/P06a（INT-24/25 = EVD-021 11 例 r2 全绿；foreign-ws 404 deny-precedence 钉死）
- IN_PROGRESS: T-09 余 INT-26..32（params-b.md :211 起顺次：INT-26/27 groups 列表+成员、INT-28/29 projects、INT-30/31 channels、INT-32 webhook test-delivery）
- 提交: 本卡独立 commit（test(enterprise/workspace) 主题）
- 下一步唯一动作: P06b——INT-26+INT-27 参数矩阵（GET /groups 列表 + GET /groups/{id}/members）

## 2026-12-09T05:5xZ — CP-19

- DONE: T-09/P06b（INT-26/27 = EVD-022 14 例净稿全绿；归属可见性+跨群游标拒两关键语义实证）
- IN_PROGRESS: T-09 余 INT-28..32（params-b.md :245 起：INT-28/29 projects、INT-30/31 channels、INT-32 webhook test-delivery）
- 提交: 本卡独立 commit（test(enterprise/group) 主题）
- 下一步唯一动作: P06c——INT-28+INT-29 projects 参数矩阵（workspace_id 必填/status 枚举/游标 filter 双绑定）

## 2026-12-09T06:0xZ — CP-20

- DONE: T-09/P06c（INT-28/29 = EVD-023 14 例 r2 全绿；status filter 实证+foreign-ws 403 钉死）
- IN_PROGRESS: T-09 余 INT-30..32（params-b.md :259 起：INT-30/31 channels、INT-32 webhook test-delivery；夹具 chn_a1/chn_a2 现成）
- 提交: 本卡独立 commit（test(enterprise/project) 主题）
- 下一步唯一动作: P06d——INT-30+INT-31 channels 参数矩阵（scope 语义+详情）

## 2026-12-09T06:1xZ — CP-21

- DONE: **T-09 全收口**（INT-24..32=57 例 EXECUTED_PASS，EVD-021..024；尾卡 INT-30/31/32=EVD-024 18 例 r3 全绿）
- IN_PROGRESS: T-10/P07 INT-33..42 补齐（params-c.md 顺次：INT-33..37 customer-service seats 族+workspaces 写族、INT-40..42 channels 写族）
- 提交: 本卡独立 commit（test(enterprise/channel,webhook) 主题）
- 下一步唯一动作: P07a——INT-33+INT-34 customer-service seats 读族参数矩阵（params-c.md :16 起）

## 2026-12-09T06:2xZ — CP-22

- DONE: T-10/P07a（INT-33/34 = EVD-025 13 例净稿全绿；usage 列名=counter 真值沉淀）
- IN_PROGRESS: T-10 余 INT-35..42（INT-35/36 seats 写族、INT-37/38/39 workspaces 写/读改、INT-40/41/42 channels 写族）
- 提交: 本卡独立 commit（test(enterprise/cs) 主题）
- 下一步唯一动作: P07b——INT-35+INT-36 customer-service seats 写族参数矩阵（create 幂等快照+额度 409+PATCH 部分）

## 2026-12-09T06:3xZ — CP-23

- DONE: T-10/P07b（INT-35/36 = EVD-026 19 例 r3 全绿；customer_service_event 审计表+额度门先于 duplicate 两真值）
- IN_PROGRESS: T-10 余 INT-37..42（INT-37/38/39 workspaces 写族、INT-40/41/42 channels 写族）
- 提交: 本卡独立 commit（test(enterprise/cs) 主题）
- 下一步唯一动作: P07c——INT-37+INT-38+INT-39 workspaces 写族参数矩阵（POST/PATCH/DELETE 全生命周期）

## 2026-12-09T06:4xZ — CP-24

- DONE: T-10/P07c（INT-37/38/39 = EVD-027 23 例 r9 全绿；owner-admin 门+默认空间 handover 双真值钉死）
- IN_PROGRESS: T-10 余 INT-40..42（channels 写族 POST/PATCH/DELETE，params-c.md :140 起）
- 提交: 本卡独立 commit（test(enterprise/workspace) 主题）
- 下一步唯一动作: P07d——INT-40+INT-41+INT-42 channels 写族参数矩阵

## 2026-12-09T06:5xZ — CP-25

- DONE: **T-10 全收口**（INT-33..42=76 例 EXECUTED_PASS，EVD-025..028；尾卡 INT-40/41/42=EVD-028 21 例 r2 全绿）
- IN_PROGRESS: T-11/P08 INT-43..50 补齐（params-c.md :176 起：INT-43 directory sync+INT-45..48 source 读族+INT-49 memberships PATCH+INT-50 messages）
- 提交: 本卡独立 commit（test(enterprise/channel) 主题）
- 下一步唯一动作: P08a——INT-45+INT-46+INT-47+INT-48 directory source 读族参数矩阵（params-c.md :218 起，ibs_ 域另有 P10 卡）

## 2026-12-09T07:0xZ — CP-26

- DONE: T-11/P08a（INT-45..48 = EVD-029 20 例 r3 全绿；ext-org 资源定位 404 真值）
- IN_PROGRESS: T-11 余 INT-43+INT-49+INT-50（INT-43 directory sync 重 op、INT-49 memberships PATCH、INT-50 messages）
- 提交: 本卡独立 commit（test(enterprise/directory) 主题）
- 下一步唯一动作: P08b——INT-49+INT-50 参数矩阵（memberships PATCH+messages 发送；INT-43 sync 重 op 随后）

## 2026-12-09T07:1xZ — CP-27

- DONE: T-11/P08b（INT-49/50 = EVD-030 19 例 r4 全绿；channel 消息三表真名沉淀）
- IN_PROGRESS: T-11 唯一余项 INT-43 directory sync（重 op；需 source 正例种子链——managed/订阅者/ext-org 正例均可由 sync 种出，随后可回填 INT-46/47/49 读族正例）
- 提交: 本卡独立 commit（test(enterprise/directory,message) 主题）
- 下一步唯一动作: P08c——INT-43 directory sync 参数矩阵（params-c.md :176；bootstrap/App 两域面）

## 2026-12-09T07:2xZ — CP-28

- DONE: **T-11 全收口**（INT-43/45..50=EVD-029..031；INT-43=EVD-031 15 例 r2 全绿）——**T-05..T-11 全部 DONE：57 op×参数级真实 HTTP 套件 474 例 EXECUTED_PASS**
- IN_PROGRESS: P10 安全专项（ibs_ 卡复现 IDEFC-001/002+群 scope 403+SSRF 面复核）→ P11 覆盖率门禁 → P12 终审
- 提交: 本卡独立 commit（test(enterprise/directory) 主题）
- 下一步唯一动作: P10——ibs_ 域参数卡（intbe02_sso_support:sys_http 驱动 INT-16/17 复现 IDEFC-001 500/IDEFC-002 过滤失效；INT-10 群 scope 403；SSRF 面复核）

## 2026-12-09T07:3xZ — CP-29

- DONE: P10 安全专项（EVD-032 6 例 r3 全绿；IDEFC-001 升 CONFIRMED×2；CD-037 新账；SSRF 面维持 P04h 留证）
- IN_PROGRESS: P11 覆盖率门禁（CASE_CATALOG 零占位门+op 覆盖门接入 checks 脚本）→ P12 终审
- 提交: 本卡独立 commit（test(enterprise/security) 主题）
- 下一步唯一动作: P11——覆盖率门禁脚本（参数级覆盖 op 数=57/57+CASE_CATALOG 零占位断言，接 scripts/checks）

## 2026-12-09T07:4xZ — CP-30

- DONE: P11 覆盖率门禁 GREEN（EVD-033；check_intapi_param_coverage.py 57/57 op+零占位+状态前缀门）
- IN_PROGRESS: P12 终审（FINAL_REPORT.md 16 项统计+验收标准对账）→ RUN 收官
- 提交: 本卡独立 commit（feat(checks) 主题）
- 下一步唯一动作: P12——FINAL_REPORT.md 终审报告（16 项统计口径全对账）并呈属主

## 2026-12-09T07:5xZ — CP-31（终审）

- DONE: P12 终审（FINAL_REPORT.md 16 项统计对账；RUN_STATE 终态行；RUN **CLOSED_CANDIDATE**）
- 全程对账: T-00..T-12 全 DONE；57/57 op；480 例真 HTTP 绿；37 commits（worktree 干净）；未 push/PR（待属主）
- 下一步唯一动作: 呈属主——FINAL_REPORT.md + 6 条 IMPLEMENTATION_DEFECT + CD-031..037 裁决；push/PR 待令

## 2026-12-17T06:3xZ — CP-32（R05c，IMBOY_Internal_API_ROOT 车道续窗）

- DONE: R05c——INT-64/65 参数级真实 HTTP 矩阵（EVD-038：INT-64 10 例 + INT-65 12 例 = 22 例 EXECUTED_PASS；catalog 58→60 op，余 INT-66/67 两 op 归 R08 补齐）
- 坑账新增：绑定的 ibs_ 源 sync 须预种目录组织源行；跨源同 external_id 部门 name 唯一；池连接 jsonb 回文本需解码（详见 EVD-038）
- 下一步唯一动作: R06——group 家族四套件（param/roles_archive/read_patch/list_members）换 sys_headers 腿 + enterprise_group_source_grant 授权清理

## 2026-12-17T07:0xZ — CP-33（R06，IMBOY_Internal_API_ROOT 车道续窗）

- DONE: R06——群域显式授权依赖删除（契约 §5）：三门改判 org 绑定、INT-26 org 域行集、迁移 392 落幕 grant 表、manifest/叶子/bundle/endpoints/disposition 同步（EVD-039：七套件 112 例全绿，含 62-op conformance 回归）
- 坑账新增：BE06 系 env 门、uq_eesp_source_user 与 sso 种子冲突、bind_tx 仅 App 域（详见 EVD-039）
- 下一步唯一动作: R07——身份/目录/SSO 家族套件腿迁移（identity/directory sync/provision/source_read/resolved 等仍 App 腿）+ GI-31 复测

## 2026-12-17T07:3xZ — CP-34（R07，IMBOY_Internal_API_ROOT 车道续窗）

- DONE: R07——身份/目录/SSO 家族八套件全绿（132 例；六套件腿迁移 + 两套件纯复验；INT-57-PARAM-013 App 凭证负例翻转 404→401 invalid_credential；EVD-040）
- 下一步唯一动作: R08——消息、公告、客服家族腿迁移 + INT-66/67 PARAM 补齐（目录收口到 62 op）

## 2026-12-17T07:2xZ — CP-35（R08，IMBOY_Internal_API_ROOT 车道续窗）

- DONE: R08——消息/公告/客服 8 族参数套件 ibs_ 腿迁移 + INT-66/67 PARAM 矩阵（EVD-041：INT-66 23 例 + INT-67 6 例 = 29 例 EXECUTED_PASS；catalog 60→62 op 全覆盖，29 行新增）
- 产品修复：`enterprise_message_payload` ibs_ file/image 消息 application_id unconditionally read badarg→500 修复；`enterprise_message_logic:resolve_active_identity` 缺 recipient → 400 invalid_request 守卫
- 坑账新增：INT-23 ibs_ 腿 = 系统投递列表语义（须先 INT-52 system webhook 配置，信封无 summary）；INT-09/10/50 system sender 用 `esys_<sysid>` 影子账号；ext_h1 在本源映射 PRIN_A(995014)
- 并入后状态: feat/internal-api-root-main（本合并提交）；R06/R07 已在 main。下一步 R09/R10/R11/R12/R13/R14/R15（见任务包 STATUS）
