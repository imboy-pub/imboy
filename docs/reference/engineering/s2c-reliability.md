# S2C 删除可靠性 / S2C deletion reliability

## 中文

本候选实现 [#223](https://github.com/imboy-pub/imboy/issues/223) 的删除动作闭环，
发布验收继续 **BLOCKED**。动作分类见 [s2c-actions.tsv](s2c-actions.tsv)，
逐动作与设备账本见 [s2c-device-ledger.tsv](s2c-device-ledger.tsv)，
真实停库命令见 [S2C PG30](../../guides/operations/s2c-pg30.md)。

### 选择与边界

| 方案 | 结论 |
|---|---|
| PG 内原子删除与通知 | 能关闭健康库时的事务裂口，停库期间仍无法受理。 |
| 所有 S2C 帧统一 append | 无法保留安全控制、短时在线提示和同步应答的独立语义。 |
| 受保护的删除业务事件与既有 projector | 采用。复用已有租约、Ra 去重容量、消费者 checkpoint、S2C staging 和逐设备 ACK。 |

三种动作 `C2C_DEL_EVERYONE`、`C2G_DEL_EVERYONE`、`C2G_DEL_FOR_ME`
使用一个稳定 WAL 事件身份，绑定租户、cutover 代、动作、操作者、会话和原消息。
受理时复核原件见证及租约，群动作冻结合法成员集合。成功返回
`payload.wal.{event_id,partition,seq}`；提交结果不明时返回显式 unknown。
原件投影水位完成后，在同一 PG 事务中删除、写 tombstone、建立全部通知义务并提交
checkpoint。按事件与接收 UID 派生通知 ID，投影重放沿用原身份。
EVERYONE 的收件集合包含操作者账号，使其其他设备也承担独立的应用与 ACK 义务。
C2C 自通知通过 `payload.peer_id` 绑定原会话；当前连接的成功回复不能替代持久投递。
FOR_ME 仍仅通知操作者自己的设备。

群通知投递还需满足原件以来的连续成员资格，以及 PG 当前群、成员、频道和组织
授权。无法判定时保留 pending。REST ACK 及共享 offline GET 的 DID 必须匹配
经过认证的会话；A 设备确认不能代替 B 设备确认。
迁移321必须先于含新历史查询的 Backend 启动。旧原件缺少 v18 来源见证时明确拒绝，
不执行 PG 删除回退。历史可删除性需要可信迁移覆盖率另行签收。

配套 [Journal #15](https://github.com/imboy-pub/imboy-journal/pull/15) 的实际提交
`bcef84b510f2baa562a4a1b5382fe75859a7ebaf` 已固定在 `include/deps.mk`。
配套 [Flutter #148](https://github.com/imboy-pub/imboy-flutter/pull/148) 使用既有
SQLite 隐藏记录保护先删后收，只有本地应用完成后才能 ACK。

### 本轮主线与证据

Backend 基线 `ebd4b61fbfd3a823ab93603ad8093e4325ed8dec` 已含 #240/#241 群授权、
#228 C2C WAL 文档及 INT-57/OA 开通改动。主线占用迁移320，本候选顺延为321；
INT-57 契约、组织角色来源迁移和新增 CI 门禁均保留。#242/#243 已关闭，#244 的
群投票并发修复仍独立评审。新增 OA 代码未另行实现本候选的 S2C 删除链路。
本候选没有重做 #221/#222/#224 的正文投递路径。Flutter 基线为
`eec52b48659f5982f205b21be02d1d87d281a1de`，保留已合并群事件修改。

本轮 OTP29.1.2 定向执行了17项投影/权限、5项补扫、8项入口和21项原离线存储
EUnit。真实 PostgreSQL 18.7 执行了3项设备收据 EUnit，以及 staging失败、
第二个群成员失败、提交前杀进程、重放、5个历史入口和群/成员撤销的 SQL 验证。
群删除单独提交后仍保留单聊原件。新主线 rebase 和操作者收件义务修改后，受影响
的故障、PG、设备和联合验收均已复验。生产动作扫描为86行、166调用点、
0未分类；探针判断回归19项通过。230行账本中26行是当前分层验证 PASS，
204行仍为 NOT_RUN；它们不是230个已执行测试。具体命令与边界在专项 README 中记录。
Journal 配套全量69项 EUnit和xref通过；小容量、回收、真实snapshot、VM重启均复验。
当前 Backend→真实单成员Ra→PG联合验收也已通过，确认3条删除、6条通知、
重复投影不多推及两端checkpoint一致。未入群和已撤权原作者分别提交两种群删除
的4个负例得到真实拒绝，事件/序号/pending不变，原件及timeline保留；
授权预热与源PG数据仍使用夹具。

契约、迁移、清单和新增主线quality检查通过。Elvis当前门禁 **FAIL**：隔离的原始
`ebd4b61` main和候选均有相同的16个新增违规，全部属于7个OA文件；这些文件在
候选中与main逐字节一致。S2C新增违规为0，没有修改checker或baseline。
后续全量类型门在 `89273efe` 报告5条新增告警：4条对应未修改的OA代码，
1条来自租约缓存把真实签名租约 `{map(), binary()}` 错写成 `map()`。
已更正prepare/get/cached的3处spec；同一PLT定向对照使该S2C告警从1降至0，
两次因相同18个外部未知函数均EXIT2，不能称全量类型门已通过。
2项缓存与原8项入口、真实Ra/PG联合验收再次通过，新提交的全量CI继续单独核对。
OA相关模块与main逐字节一致；原main完整Dialyzer重跑仍为NOT_RUN。

早先“见证没有上界”的判断遗漏了既有去重预算，现更正。新增见证只发生在通过
`max_dedup_entries` 检查的原件受理中，原件去重墓碑保留，因此见证数不超过
保留的去重条数。没有新增 TTL 或容量开关；长期高基数内存和快照性能仍未测量。

Backend全量入口 `IMBOYENV=local make eunit` 已尝试，因缺少当前工作区受信的
quality STATE 在 full_reserve 阶段退出，实际全量测试为 **NOT_RUN**。
旧 `msg_s2c_logic_tests` 的15个函数均保留并通过编译，但完整应用 runner 缺少
`imboy.app`，该套件执行为 **NOT_RUN / ENV_MISSING**。
Flutter本地缺少SDK；当前候选 `2f918f305495d19971d147a995b2481c437475fa`
的Analyzer和Linux SQLite CI已通过。目标测试实际27/27、0失败、0跳过，包含
本轮新增的5个操作者通知用例；产物16259397141的源码tree与目标文件哈希均匹配。
三种删除的宿主SQLite先删后收账本已更新PASS，真机与部署范围保持独立。完整release、
三节点新删除故障切换、真实1800秒停库、真机UI仍为 **NOT_RUN**。五个缺失的持久动作处理器
`channel_admin_added/removed/role_updated`、`moment_at`、`schedule_remind`
仍是业务可见性缺口，帧保留pending。86行分类不表示全部持久动作已获得WAL-only保证。
本轮修正尚未合并的v18候选。已受理事件不改写冻结收件集合；旧预发布v18 WAL的
跨候选恢复或补发操作者通知没有得到保证，验收使用本轮配套版本和全新原件。

## English

This candidate implements the deletion slice of #223. Release acceptance remains
**BLOCKED**. The linked action matrix records actual emitters and their policies;
the device ledger separates current checks from historical evidence and unrun
deployment cases. The PG30 runbook provides the real outage command.

A PostgreSQL-only transaction can close the healthy-database gap but cannot
accept changes during an outage. Persisting every S2C frame would change the
semantics of security controls, ephemeral events and synchronous responses.
The selected design uses one guarded deletion event and reuses existing leases,
Ra dedup limits, projector checkpoints, S2C staging and per-device receipts.

The three delete actions have stable identities bound to tenant, cutover epoch,
action, actor, conversation and original message. Admission rechecks source proof
and leases and freezes the authorized group audience. Success returns a WAL
receipt; an uncertain commit is explicitly unknown. After source projection has
completed, deletion, scoped tombstones, all notification obligations and the PG
checkpoint commit together. Notification IDs derive from the event and recipient.
EVERYONE includes the actor's account, with independent delivery obligations on
its devices. Direct self-notices bind the original conversation through
`payload.peer_id`; a reply on the initiating socket is not durable delivery.
FOR_ME remains restricted to the actor's devices.

Group delivery rechecks uninterrupted membership and current PG group/member,
channel and organization eligibility. An unavailable authorization query preserves
pending delivery. REST ACK and shared offline reads bind DID to the authenticated
session. One device's ACK cannot acknowledge its sibling device. Migration 321
must precede the new history SQL. Legacy sources without v18 proof are explicitly
refused; historical deletion availability needs a trusted migration plan.

Journal #15 is pinned to its published candidate commit in include/deps.mk.
Flutter #148 reuses local SQLite tombstones for deletion-before-original delivery
and confirms only after successful application. The Backend candidate is rebased on
`ebd4b61fbfd3a823ab93603ad8093e4325ed8dec`, preserving #240/#241, #228 and the
new INT-57/OA implementation and CI gates. Main now owns migration 320, so this
candidate uses migration 321. #242/#243 are closed; #244's group-vote concurrency
work and #221/#222/#224 message-content work remain separate. The OA changes
contain no duplicate implementation of this S2C deletion chain.

On this candidate, OTP29.1.2 suites passed 17 projection/authorization, 5 history,
8 entrypoint and 21 existing offline-storage tests. PostgreSQL18.7 passed 3 device
receipt tests and the staging/second-group-member/crash/replay/history/revocation
runner; a committed group deletion preserves the unrelated direct original.
Affected fault, PG, device and cross suites were rerun after rebasing and adding
the actor audience. The action scanner found 86 rows, 166 sites and no unclassified
site; 19 protocol-oracle tests passed. The 230-row ledger contains 26 layered PASS
observations and 204 NOT_RUN entries, not 230 executed tests.
Journal passed 69 EUnit tests and xref, including the strengthened
real-snapshot/VM-restart case. The current Backend → single-member Ra → PG runner
also passed: three tombstones, six notices and matching PG/Ra checkpoints after
fault recovery. Four absent/revoked-actor group-delete attempts are denied without
changing accepted event state or deleting the negative original/timeline.
Warmup/source-data fixtures and intercepted network sends remain in use.
These are layered tests, not one deployment drill.

Contract, migration, inventory and the new main quality checks passed. The current
Elvis gate **FAILS** with 16 identical new findings on both the isolated original
`ebd4b61` main and this candidate, all in seven unchanged OA files. S2C adds no
lint findings; the checker and baselines are unchanged.
The later full type gate on `89273efe` reported five new findings: four in
unchanged OA code and one caused by declaring the signed lease tuple as a map.
The prepare/get/cached specs now use the exported opaque lease type. With one
PLT and the same three modules, the S2C warning goes from one to zero; both runs
still exit 2 for the same 18 unknown external functions. This is not a full type
gate PASS. Two cache tests, the original eight entrypoint tests and the real
Ra/PG runner pass again; new-head full CI is checked independently.
The OA modules are byte-identical to main; a full original-main Dialyzer rerun
remains NOT_RUN.

The earlier unbounded-witness concern omitted the existing retained dedup budget.
Witness creation occurs only after successful capacity admission and is bounded
by retained source tombstones. No TTL or additional capacity switch is added.
High-cardinality memory/snapshot performance remains unmeasured.

The full Backend entrypoint was attempted but stopped at full_reserve because
the fresh worktree lacks trusted quality STATE. Full tests did not execute.
All 15 legacy S2C test functions remain and compile, but their full application
runner lacks `imboy.app`; execution is **NOT_RUN / ENV_MISSING**.
Local Flutter lacks its SDK. Current revision `2f918f305495d19971d147a995b2481c437475fa`
passed Analyzer and the Linux SQLite target suite: 27/27, zero failed or skipped,
including the five new actor-notice cases. Artifact 16259397141 matches the
candidate tree and target-file hash. The three host-SQLite deletion-before-original
ledger observations are now PASS; physical devices and deployment remain separate.
Full release, new-delete three-node failure acceptance,
the real 1800-second outage and phone UI are **NOT_RUN**. The five missing durable business consumers remain pending and are
still visibility gaps. Classification of all 86 rows does not certify WAL-only
acceptance for every durable action.
This corrects the unmerged v18 candidate. Accepted events retain their frozen
audience; cross-candidate recovery or retroactive actor notices for older
pre-release v18 WAL are not validated. Acceptance uses the coordinated revision
and fresh source messages.
