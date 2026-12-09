# RUN_STATE — IMBoy OA Zero-Touch V2

- **PLAN_ID**: `IMBOY-OA-ZERO-TOUCH-V2`（E1 一次性创建，不再重建）
- **RUN_ID**: `oa-zero-touch-v2-20261209`
- **创建**: 2026-12-09（承接 Internal API 参数级测试 RUN intapi-cov-20261208T1250Z 与 OA 免人工接入评估）
- **仓库**: `/Users/leeyi/project/imboy.pub/imboy`
- **Worktree**: `/private/tmp/imboy-oa-zero-touch`
- **分支**: `feat/oa-zero-touch-v2-20261209`
- **基线 HEAD**: `25b311c90`（main == origin/main，E1 fetch 实证 FRESHNESS=ok）
- **主检出 WIP**: docs/engineering/rtc-device-media-card.md（M）+ receipts/rtc-media-campaign-receipt.json（??）——他任务所有，不触碰

## 纪律（每阶段核对）

1. 单写者：同 worktree 同时刻仅 A0 一个代码写入者；审查/分析用只读子代理。
2. 每阶段独立 DCO commit（author email == 签行 email）。
3. 不 push、不开 PR、不合并远程；全绿后验本地 main 未被推进才合入本地 main。
4. 真实 HTTP（cowboy）+ 真实 PostgreSQL 测试；短信通道可替身，不 Mock 手机号查找/身份认证核心。
5. HARD_STOP：接管无关账号 / 自动 owner / 覆盖本地管理员 / 批量恢复不可证 / 生产库或真实短信 / 共享 worktree 冲突。
6. 连续两轮无新证据 → 停止重复尝试并记录。
7. E2 独立审查 PASS 前不建 Migration 00000320、不进 P03。

## 当前阶段

- P00 现场核对：**DONE**（P00 只读核对报告，见 EVIDENCE_INDEX EVD-001..003）
- E1 LEDGER V2.1 落盘：**DONE**（本文件与 DECISIONS/ARCHITECTURE/TASKS/CHECKPOINT/EVIDENCE_INDEX）
- E2 独立审查门：**DONE / PASS（R3）**
- P01 现状复核 + f3b：**DONE**（952a47407）
- P03/P04 INT-57 + 投影：**DONE**（10950683b；参数例 15/15 绿；P03 钉子补全 00a66c13a）
- P05 真实短信登录 E2E：**DONE**（0bdcb4bfc；6/6 绿）
- P06 角色来源模型 + C 态桥 + 00000320：**DONE**（51f52bda2/db123225f；7/7 + 迁移对称 + 回归无红）
- P07 批量幂等并发/整批回滚/原 key 重试/≤100 批时长：**DONE**（1bf7318bb/a5ee079a0；EVD-013；100 人批 614ms）
- P08 INT-57 全合同面 + CD-021 + 门禁补强：**DONE**（ca43c89ac；EVD-014；release 14/14、coverage 492 rows/58 ops）
- P09 参数全集 + E2E 16 步旅程：**DONE**（EVD-015；参数 20/20、E2E 7/7、coverage 497 rows/58 ops）
- P10 覆盖率门禁接 CI：**DONE**（EVD-016）
- P11 安全审查 + 全量回归 + FINAL_REPORT + 合本地 main（不 push）+ 清场：**DONE**（EVD-018/019；CP-10）
- **RUN 终态**：基线 main=25b311c90 → FF 合入 f443236c4 → 外部 `pull --rebase` 重放到 origin/main 4f591dc85 后 **main=9eb06e670**（SHA 重写、代码内容不变；EVD-020）；未 push；worktree/分支/测试库//tmp 已清；FINAL_REPORT 随 main。

## 恢复判据

1. worktree 存在且分支可达 → 恢复本 RUN（读 TASKS/CHECKPOINT 找边际）。
2. 基线漂移检查：合并前必须重验本地 main 未被其他任务推进。
3. 台账六件套：RUN_STATE/TASKS/CHECKPOINT/EVIDENCE_INDEX/DECISIONS + FINAL_REPORT（P11 产出）。
