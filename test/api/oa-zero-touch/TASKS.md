# TASKS — OA Zero-Touch V2

| # | 任务 | 验收标准 | 状态 |
|---|---|---|---|
| P00 | 现场核对（origin/main/基线/G1/编号/计数/迁移/既有机制/手机号登录链证据） | 全部只读实证落 EVIDENCE_INDEX | DONE |
| E1 | LEDGER V2.1 落盘（本目录五件 + P11 FINAL_REPORT） | 六件套齐、三设计+三补充冻结全文入 DECISIONS/ARCHITECTURE | DONE |
| E2 | 独立审查门：手机号登录闭环 / 角色来源模型 / Owner 边界 / 批量事务 + 三补充细节 | 独立 Agent 书面 PASS；意见→修订 DECISIONS 后复审 | **DONE / PASS（R3）**：R1 FAIL（C 态死锁/同源双 ID）→ R2 修订（D-17 pending-link 桥等 8 项）→ R3 落盘后审查门声明可给 PASS；C1-C3/N1-N3 由 P03/P06 验收核对 |
| P01 | 现状复核：G2/G3 原语 scope 贯穿、oa link 全链、INT-58 必要性评估、INT-43 响应评估、**disabled-binding 拒绝测试补齐** | 评估结论入 DECISIONS；disabled 拒绝 PG/HTTP 用例绿 | **DONE**（CP-3/EVD-005；f3b 绿） |
| P03 | INT-57 路由+handler+provision logic：六态 A-F、+86 归一、双形查重、整批单事务、user_repo:create_tx/account_ds/随机密码 | 聚焦参数测试绿（六态逐例）；合同面 P08 前 README 灰区记录 | **DONE**（10950683b；EVD-007 15/15；钉子补全 00a66c13a） |
| P04 | 成员/部门自动投影（复用 pending_projections/save_projection 链） | organization_member/organization_department_member/两个 *_source 表断言齐、projection_status=projected | **DONE**（10950683b；EVD-007） |
| P05 | 真实登录闭环 E2E：HTTP 发码（短信通道 stub）→ HTTP +86 短信登录 → 同一 user_id 出 token | 全链真实 do_login_by_code/find_user_by_type，不 Mock 核心 | **DONE**（0bdcb4bfc；EVD-008 6/6） |
| P06 | Migration 00000320（含 `enterprise_directory_pending_link` 桥表）+ INT-43 membership role 字段（**仅 ibs_ 可授 admin；App 域 role=admin→sync_tx Ctx-aware 预检 400**）+ role_source_kind/role_source_id 双列模型 + **13 写点逐一挂归属**（D-05 表）+ role-aware 投影 + 存量 admin 回填 local + **pending-link 消费（登录收尾旁路 consume_for_user/1）** | 迁移 up/down 对称；授予/撤销/转移/本地优先/存量回填/复活禁令/C 态桥消费全用例绿 | **DONE**（51f52bda2/db123225f；EVD-010..012）：00000320 up/down/re-up 实测；P06 套件 7/7；a01/a02 迁移往返基线红同步转绿 |
| P07 | 批量幂等终版 + 真实 PG 并发（同 key 并发/同人并发）、批内失败整批回滚零残留、原 key 重试一致性 | 三类并发/恢复用例绿且不变量成立 | **DONE**（1bf7318bb/a5ee079a0；EVD-013）：同 key 并发→一次执行+一次 replay；同号不同 key 经第二连接制造确定性 23505 阻塞→SAVEPOINT 收敛 A/C 不建第二账号；审计拒绝/批中 DB 错误→500+零残留+原 key 全量重试；**100 人批 614ms** |
| P08 | INT-57 全合同面（routes/boundary/router/manifest/openapi+叶子/bundle/Postman/README/endpoints/CHANGELOG/release 常量/wiring 钉子/audit policy 30→31/contract-export）+ CD-021 manifest actor 双域对齐 + 缺陷台账 triage + 覆盖率门禁补强（EXPECTED 58+参数↔台账↔测试实存校验） | release manifest 脚本 14 项绿、flatten --check 绿、contract-check 绿、门禁对 INT-57 自动发现缺口 | **DONE**（ca43c89ac；EVD-014）：14/14 PASS、coverage 492 rows/58 ops、flatten --check、contract-check 全绿；CD-001/CD-021 CLOSED；INT-54 `{id}` 归一+INT-44 补登 |
| P09 | 参数测试全清单（~28+ 例）+ 端到端 16 步（简报 §11 A-M 映射，**八表**+审计+幂等断言） | 全绿且日志留档 | **DONE**（EVD-015）：参数 20/20（016..020 新五态）+ E2E 7/7（E2E-07 16 步旅程，A-M 映射见 CP-8）；八表+两类审计+5 幂等行断言；coverage 497 rows/58 ops 复跑绿 |
| P10 | 覆盖率门禁接 CI（quality.yml 核查/接入） | 门禁在 CI 配置中真实可执行（或核查结论=已接） | **DONE**（EVD-016）：quality.yml contract-lint job 新增 “Verify internal API coverage and release manifest” 步（每 PR/push main/dev 触发）：release manifest 14/14 + coverage 497 rows/58 ops；本地 YAML 解析/actionlint/两脚本实跑全绿 |
| P11 | 独立安全审查（接管/owner/权限覆盖/批量恢复/信息泄露）+ 全量回归 + FINAL_REPORT（A-M 逐项+七层验收口径）+ 验本地 main 未动→合入本地 main（不 push）+ 清场 | 安全审查 PASS、全量绿、main 合入、现场清零 | **DONE**（EVD-018/019；CP-10）：安全审查 R1 FAIL→修复 SEC-01..08→R2 PASS；19 套件 175 tests 全绿+6 门禁；main FF 至 f443236c4→外部 pull --rebase 重放后 main=9eb06e670（SHA 重写、代码同）；worktree/分支/70 测试库//tmp 全清 |

## 依赖与门

- E2 **PASS 达成（R3）**：审查门声明"R2-1 修订落盘后可给 PASS"——R3 已落盘（D-03 判定链修正/D-17 补钉/口径收窄）；C1-C3、N1-N3 由 P03/P06 验收核对。P03 解锁；00000320 可建（内容=D-16，含 pending_link 表）。
- P03/P04 先按 member 投影；P06 后 provision 自动读同步权威角色（契约 `persons:[{external_user_id,mobile}]` 自 P03 冻结不变）。
- **C3（E2-R2）**：P03 的 C 态仅落 `link_required` 状态+指引文案；pending-link 写入与 consume_for_user 消费随 P06（00000320）启用。
- P08 合同面依赖 P03-P07 实现稳定；P09 参数测试与 P03-P07 同步演进、P08 后终态校准（结局集=11 步判定链、DB 断言=八表）。
