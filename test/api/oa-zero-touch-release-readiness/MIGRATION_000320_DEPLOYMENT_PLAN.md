# MIGRATION_00000320 生产部署评估与执行方案

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS` / P01
- 对象：`priv/migrations/00000320_organization_member_role_source.{up,down}.sql`
- 基线：`ebd4b61fb`（迁移文件与 main 一致）
- 结论时间：2026-12-09（UTC+8）
- 纪律：**未执行生产迁移**；未连接生产数据库；本文所有耗时均来自一次性沙箱 PG18 的实测或合成数据代理，生产规模标注为「未验证」。

---

## 0. 结论摘要（先读）

1. **320 是加列/建表型迁移，单文件单事务、失败整体回滚**；但**不是 Online DDL**：
   - `ALTER TABLE public.organization_member ADD COLUMN ... ADD CONSTRAINT ... CHECK` 取得 **ACCESS EXCLUSIVE**；
   - `ALTER TABLE public.enterprise_directory_membership_source ADD COLUMN role ... ADD CONSTRAINT ... CHECK` 同样取得 **ACCESS EXCLUSIVE**；
   - 两把锁**持有到整个迁移文件 COMMIT**（同一条事务），期间对这两张表的读写（含 SELECT）全部阻塞。
2. **不会无限等待**：迁移文件内 `SET lock_timeout='5s'`。实测在另一事务持有 `organization_member` AccessShareLock 时，迁移在 **5022ms** 失败，错误码 **55P03**（lock_not_available），SQL 事务回滚、schema 未变。
3. **失败会留下 dirty ledger**：实测失败后 `schema_migrations` = `320, dirty=true`；`migrate()` 会以 `{migration_dirty,...}` 拒绝继续。恢复路径实测：`erlang_migrate:force(Conf, 319)` → `up` 成功，**25ms**。
4. 空表实测：up **43ms** / down **30ms** / re-up **22ms**（一次性 marker 库，PG18）。
5. 合成规模代理（**不是生产数据**）：1,000,000 行 + 4 个索引，同一事务内：两个 CHECK 校验 **52.7ms / 40.9ms**、admin 回填（10% 行）**549ms**、COMMIT **4.2ms** → 持锁窗口约 **0.65s**；100,000 行对应约 **66ms**。`organization_member` 的 3 个触发器只绑定 `UPDATE OF status/role`，回填只改 `role_source_kind`，**不会触发**它们。
6. **生产规模未验证**：无法在不接触生产库的前提下得到真实行数/索引膨胀/长事务分布；不得把第 5 条当作生产耗时承诺。
7. **建议**：若生产 `organization_member` 的实测规模在可接受窗口内（建议先只读采集行数与表大小），按 §8 维护窗口执行；若超过阈值（建议 > 5,000,000 行或 > 2GB），**不要直接跑 320**，转 §10 的 owner 决策（改写 320 为 NOT VALID + 分批回填 + VALIDATE 的两阶段形态，或接受更长停机窗口）。

---

## 1. 迁移身份与顺序

| 项 | 值 |
|---|---|
| 文件 | `00000320_organization_member_role_source.up.sql`（5388 bytes）/ `.down.sql`（824 bytes） |
| 版本号 | 320（P10 追加 321 通知表，见 §11；部署时 320→321） |
| 前序 | 319 `group_notice_card_outbox` |
| 命名/配对门禁 | Migration files gate (ADR-0002) 在基线 CI **success** |
| 依赖 | 00000113（`organization_member` 表与 3 触发器）、角色来源账本/待关联表为本迁移新建 |

`imboy_migrate:migrate/1` 使用 `erlang_migrate` **0.3.4**（`include/deps.mk` pin: `v0.3.4`），`strict => true, strict_bootstrap => fail`；按 `schema_migrations_history` 检测乱序，发现乱序直接 `{out_of_order, Versions}`，不会静默跳过。

---

## 2. Migration Runner 的事务、锁与超时语义（代码实证）

| 语义 | 实证 |
|---|---|
| 单文件原子 | `erlang_migrate_pg:exec_sql/2` 把整个 SQL 文件包在 `BEGIN … COMMIT`；任一语句失败 → `ROLLBACK`（`src/erlang_migrate_pg.erl` `with_pg_transaction/2`、`run_sql/2`） |
| 版本先标 dirty | `run_one_up` 先 `set_version(Version, true)`，执行 SQL，成功后 `set_version(Version, false)`；失败保持 dirty |
| 迁移互斥 | `pg_try_advisory_lock(phash2(schema_migrations))`，默认 **15s** 获取超时（`erlang_migrate.erl` `with_lock/2`，`?DEFAULT_LOCK_TIMEOUT=15000`） |
| 版本表 | `schema_migrations` 单行 `version,dirty`；strict 模式另有 `schema_migrations_history` |
| 文件内超时 | 320 自行 `SET lock_timeout='5s'` / `SET statement_timeout='15min'`（session 级；迁移连接用后即关，不会泄漏到连接池） |
| 迁移后置校验 | `imboy_migrate:migrate/1` 在所有迁移后执行 `verify_c2c_order_guards/1`（要求 3 个 C2C 触发器）；该校验失败会在 320 已提交后报错，需预检 |

**重要区分**：
- `lock_timeout` 只限制**获取锁**的等待（5s）；一旦拿到 ACCESS EXCLUSIVE，**持有时间不受 5s 限制**，只受每条语句 `statement_timeout=15min` 约束。
- 迁移期间**不是**“只锁新表”：`organization_member` 与 `enterprise_directory_membership_source` 都会被 ACCESS EXCLUSIVE 锁定到 COMMIT。

---

## 3. 语句级锁与成本分析（up）

| # | 语句 | 锁 | 是否扫描/重写 | 风险 |
|---|---|---|---|---|
| 1 | `ALTER TABLE organization_member ADD COLUMN role_source_kind text, ADD COLUMN role_source_id bigint` | ACCESS EXCLUSIVE | 否（catalog-only） | 锁本身是主要成本；之后全程持锁 |
| 2 | `ADD CONSTRAINT ck_om_role_source_kind CHECK (...)` | ACCESS EXCLUSIVE（已持有） | **全表扫描校验**（未用 NOT VALID） | O(N) 扫描，持锁 |
| 3 | `ADD CONSTRAINT ck_om_role_source_pair CHECK (...)` | 同上 | **全表扫描** | 同上（两约束可能各扫一遍） |
| 4 | `UPDATE organization_member SET role_source_kind='local' WHERE role='admin' AND role_source_kind IS NULL` | RowExclusive（自持 ADE） | **全表扫描 + 更新全部 admin 行** | WAL/堆膨胀；不触发 status/role 触发器；仍是 O(N) |
| 5 | `ALTER TABLE enterprise_directory_membership_source ADD COLUMN role text NOT NULL DEFAULT 'member'` | ACCESS EXCLUSIVE | 否（PG11+ fast default） | 第二张表被锁 |
| 6 | `ADD CONSTRAINT ck_edms_role CHECK (role IN ('member','admin'))` | 同上 | **全表扫描** | 该表通常远小于成员表 |
| 7 | `CREATE TABLE organization_member_role_grant` + 1 唯一部分索引 + 1 普通索引 | 新表，无既有表冲突 | 空表，快 | 外键指向 `organization_member`，会取父表 `ROW SHARE`（与自持 ADE 兼容） |
| 8 | `CREATE TABLE enterprise_directory_pending_link` + 2 唯一部分索引 + 1 普通索引 | 新表 | 空表，快 | 外键指向 `user`，取 `user` ROW SHARE |
| 9 | 2 条 `GRANT ... TO v5_app_runtime` | catalog | 否 | 快 |

**down**：`DROP TABLE` ×2、`DROP COLUMN`/`DROP CONSTRAINT` ×2 表，全部 ACCESS EXCLUSIVE；同样单事务。**down 会丢弃本次引入的全部数据**（role 归属、grant 账本、pending-link 配对），不是无损回滚。

---

## 4. 实测证据（一次性沙箱 PG18，非生产）

环境：`oa-sandbox-pg18` @ `127.0.0.1:15432`（PostgreSQL 18.7）；一次性 marker 库；`erlang_migrate` 0.3.4；`migration_target => 319` 后由 runner 执行 320。

### 4.1 up → down → up（空表）

```text
after_up   version={ok,320,false}  schema_migrations=[320:false]
after_down version={ok,319,false}  schema_migrations=[319:false]
after_reup version={ok,320,false}  schema_migrations=[320:false]
OA320_DRILL up_ms=43 down_ms=30 reup_ms=22 ...
```

结构断言（up 后存在 / down 后消失）：
- `organization_member.role_source_kind`、`role_source_id`
- `enterprise_directory_membership_source.role`
- 表 `organization_member_role_grant`、`enterprise_directory_pending_link`
- 索引 `uq_omrg_active_grant`、`i_omrg_active_transfer`、`uq_edpl_active_person`、`uq_edpl_active_user`、`i_edpl_active_user`
- 约束 `ck_om_role_source_kind`、`ck_om_role_source_pair`、`ck_edms_role`、`ck_omrg_*`、`fk_omrg_member`、`ck_edpl_*`

### 4.2 锁冲突与 55P03

另一连接执行 `BEGIN; SELECT 1 FROM organization_member LIMIT 1;`（持有 AccessShareLock），然后在迁移连接执行 `up`：

```text
lock_ms=5022
lock_result={error,{sql_exec_failed,{error,<<"55P03">>}}}
version after failure={ok,320,true}     %% dirty
schema after failure=absent             %% 事务已回滚
force(319) -> up: recover_ms=25, ok
```

**结论**：锁冲突时 5s 快速失败、schema 无损，但必须按 §7 清 dirty；`force(319)` 前必须先确认 schema 确实未变。

### 4.3 合成规模代理（明确不是生产数据）

方法：独立 scratch 表，列/索引近似 `organization_member`（PK + `(org,role,status)` + `(uid,org,status)` + 单 owner 部分唯一索引），同一事务内执行“加列 + 两个 CHECK + admin 回填（10%）”。

| 规模 | 加列 | CHECK #1 | CHECK #2 | 回填 10% admin | COMMIT | 持锁窗口（合计） |
|---|---|---|---|---|---|---|
| 100,000 行 | 0.53ms | 5.0ms | 4.7ms | 53ms | 3.5ms | ≈ 66ms |
| 1,000,000 行 | 0.51ms | 52.7ms | 40.9ms | 549ms | 4.2ms | ≈ 0.65s |

说明：合成表无触发器、无 WAL 压力、无并发；`organization_member` 的真实 3 个触发器只绑定 `UPDATE OF status/role`，回填不触发。生产行数、索引膨胀、autovacuum 状态未知，**无法据此承诺生产耗时**。

---

## 5. 对现有登录与消息业务的影响

- 直接阻塞面：任何访问 `organization_member` / `enterprise_directory_membership_source` 的查询（企业组织上下文、成员校验、OA 目录读、后台管理）在持锁窗口内全部等待。
- 核心消息路径（C2C/C2G 收发、WS 长连接）通常不读这两张表，**不直接受影响**；但若企业频道/群权限校验在消息发送链路读取 `organization_member`，该链路会在窗口内阻塞。
- 登录（手机号/验证码）读 `user` 与登录限流，不读 `organization_member`；**登录主链不直接受影响**，但登录后加载企业上下文的请求会等待。
- 迁移使用独立连接与 advisory lock，不会与业务连接池争用同一连接。

---

## 6. 新旧代码兼容性

| 场景 | 结论 |
|---|---|
| 新代码先于 320 启动（schema=319） | **不可**：新代码会查询 `role_source_kind` / `pending_link` / `role_grant`，缺列/缺表直接报错 |
| 旧代码在 320 之后继续运行（混合窗口） | 基本可用：新列可空、`membership_source.role` DEFAULT `'member'`、旧代码不写 grant/pending_link。**但**旧代码的本地 admin 写入不会带 `role_source_kind='local'`，留下 `(NULL,NULL)` 的 admin；新代码的 `demote_or_transfer` 只处理归属匹配本来源的行，`rederive_tx` 只提升 member→admin，因此这些 NULL admin **不会被 OA 撤权自动清理**（sticky）。 |
| 混合窗口建议 | 停止旧代码 → 执行 320 → 启动新代码（或极短滚动窗口）；切流后审计 `role='admin' AND role_source_kind IS NULL` 的行并按本地治理补 `local` 或撤权。 |
| 320 已应用后回滚代码 | 旧代码可运行（忽略新列/表）；但新代码写入的 grant/pending-link 数据会滞留，需保留表或按 §7 回滚。 |
| down + 新代码 | **不可**：新代码缺列/缺表。必须与代码回滚同窗口执行。 |

---

## 7. 备份、失败恢复与回滚限制

### 7.1 备份前置（必须）

1. 逻辑备份或 PITR 快照二选一；优先 PITR（可恢复到迁移前时点）。
2. 备份后**在演练库验证可恢复**（至少验证 `schema_migrations` 与 `organization_member` 行数）。
3. 记录迁移前基线：
   ```sql
   SELECT count(*) FROM organization_member;                                  -- N
   SELECT count(*) FROM organization_member WHERE role='admin';               -- A
   SELECT count(*) FROM enterprise_directory_membership_source;               -- M
   SELECT version, dirty FROM schema_migrations;                              -- 期望 319,false
   SELECT count(*), max(version) FROM schema_migrations_history;              -- 期望一致
   ```

### 7.2 失败恢复决策树

| 现象 | 判断 | 动作 |
|---|---|---|
| 5s 内 `55P03` | 未拿到锁，SQL 事务回滚，schema=319 | 查 `pg_blocking_pids`/长事务；**不要盲目重试**；清理阻塞后 `force(319)` → `up` |
| 任一语句超时/报错 | 事务回滚，schema=319，ledger dirty=320 | 修复根因 → 校验 schema 未变 → `force(319)` → `up` |
| COMMIT 后 ledger 更新失败（网络/进程） | schema 可能=320，ledger dirty=320 | **先验 schema**：列/表存在→`force(320)`；不存在→`force(319)` 后重跑 |
| 启动时已 dirty | 上一次迁移未收尾 | HARD_STOP：先人工确认 schema 状态，禁止直接 `up` |
| `schema_migrations_history` 缺行/乱序 | strict 门禁 | HARD_STOP：按 DBA 流程修历史，禁止跳过 |

恢复命令（在仓库根、指向目标库；**force 前必须先验 schema**）：

```erlang
%% erl -pa ebin -pa deps/*/ebin -noshell -eval '...'
Conf = #{conn => Conn, dir => "priv/migrations", strict => true},
ok = erlang_migrate:force(Conf, 319),   %% 或 320，取决于实际 schema
ok = erlang_migrate:up(Conf).
```

### 7.3 回滚限制（down）

- down 会 DROP 两张新表与两列归属：**grant 账本、pending-link 配对、角色归属全部丢失**；不可恢复（除非用备份）。
- down 同样是 ACCESS EXCLUSIVE、单事务；失败同样留 dirty。
- 若新代码已写入 grant/pending-link，**优先选择 PITR/逻辑备份恢复**而不是 down（除非明确接受数据丢失）。
- down 必须与代码回滚同窗口；禁止新代码 + down schema 并存。

---

## 8. 生产执行方案（维护窗口）

### 8.1 前置检查（任一不满足 → HARD_STOP）

```sql
-- 1) 版本/脏位
SELECT version, dirty FROM schema_migrations;                 -- 必须 319,false
SELECT count(*), max(version) FROM schema_migrations_history; -- 必须与上一致
-- 2) 迁移后置校验依赖
SELECT count(*) FROM pg_trigger
 WHERE NOT tgisinternal AND tgname='trg_00_c2c_order_guard'
   AND tgenabled IN ('O','A')
   AND tgrelid IN ('public.msg_store_staging'::regclass,
                   'public.msg_c2c'::regclass,'public.msg_store'::regclass)
   AND tgfoid=to_regprocedure('public.fn_c2c_order_write_guard()');  -- 必须 3
-- 3) 规模（决定窗口；只读）
SELECT reltuples::bigint, pg_size_pretty(pg_total_relation_size('organization_member')),
       pg_size_pretty(pg_total_relation_size('enterprise_directory_membership_source'))
  FROM pg_class WHERE oid='organization_member'::regclass;
-- 4) 长事务/阻塞者（必须为空）
SELECT pid, state, now()-xact_start AS xact_age, left(query,80)
  FROM pg_stat_activity
 WHERE datname=current_database() AND xact_start IS NOT NULL
   AND now()-xact_start > interval '30 seconds';
-- 5) 无并发迁移
SELECT * FROM pg_locks WHERE locktype='advisory';
```

规模判定建议：`reltuples > 5,000,000` 或总大小 `> 2GB` → 暂停执行，转 §10 owner 决策。

### 8.2 执行顺序

1. 停止/冻结 OA 目录写入（INT-43 同步、INT-57 开通）与后台成员变更；保留读。
2. 记录 §7.1 基线。
3. 备份 + 验证。
4. 执行迁移（仅允许单实例；`imboy_migrate:migrate/1` 或发布脚本的迁移步骤）：
   - 迁移链按序 **320 → 321**（一次 `migrate/1` 连续应用；321 见 §11）。
   - 预期：日志 `applying up 320` → `applied up 320` → `applying up 321` →
     `applied up 321` → `all migrations applied`；耗时以实测为准。
5. 立即执行 §8.3 后置校验（320 与 321 各自断言）。
6. 启动新代码（若采用停旧启新）。
7. 冒烟：手机号验证码登录、企业上下文、OA 目录读、INT-57 单条 `link_required`（合成数据）、登录响应 `enterprise_notices`（321 面）。
8. 解冻 OA 写入；观察 30 分钟。

### 8.3 后置一致性校验

```sql
SELECT version, dirty FROM schema_migrations;                  -- 最终必须 321,false（320→321 全应用）
-- history：同时含 320 与 321、无乱序、行数与已应用迁移数一致
SELECT version FROM schema_migrations_history WHERE version IN (320,321) ORDER BY version;
SELECT count(*) FROM organization_member WHERE role='admin' AND role_source_kind IS NULL; -- 迁移刚完成时应为 0
SELECT count(*) FROM organization_member WHERE role='admin' AND role_source_kind='local'; -- 应等于迁移前 A
SELECT count(*) FROM organization_member_role_grant;           -- 迁移刚完成时应为 0
SELECT count(*) FROM enterprise_directory_pending_link;        -- 迁移刚完成时应为 0
-- 结构（与 §4.1 同一组断言）
```

321 专属断言：

```sql
-- 表/索引/约束存在
SELECT to_regclass('public.enterprise_user_notice');                       -- 非 NULL
SELECT indexname FROM pg_indexes
 WHERE tablename='enterprise_user_notice' AND indexname IN ('i_eun_unseen','i_eun_user');  -- 2 行
-- 授权正确（v5_app_runtime 可 SELECT/INSERT/UPDATE）
SELECT grantee, privilege_type FROM information_schema.role_table_grants
 WHERE table_name='enterprise_user_notice' AND grantee='v5_app_runtime';   -- 3 行
-- kind 约束
SELECT conname FROM pg_constraint WHERE conrelid='public.enterprise_user_notice'::regclass
   AND conname='ck_eun_kind';                                              -- 1 行
```

应用侧：`/api/internal/v1/directory/sync` 只读探测、企业上下文读取、短信登录成功、登录响应含 `enterprise_notices` 字段（321 面，空列表亦视为功能在线）。

### 8.4 中止条件

- `55P03` / `lock_timeout`：立即中止，不清锁、不重试；先定位阻塞者。
- `statement_timeout`（15min）或任何 SQL 错误：中止，按 §7.2 恢复。
- 后置校验任一失败：中止解冻，回滚代码/按备份恢复，禁止继续写。
- 迁移期间出现业务错误率突增：中止后续步骤，评估是否回滚。

---

## 9. 未验证项（必须如实标注）

| 项 | 状态 | 说明 |
|---|---|---|
| 生产 `organization_member` 真实行数/大小 | **未验证** | 未连接生产库；需 DBA 只读采集 |
| 生产规模下的锁窗口 | **未验证** | 合成 1M 行仅作代理，不是承诺 |
| 生产索引膨胀/autovacuum/长事务分布 | **未验证** | 直接影响 ALTER 等锁与扫描耗时 |
| 生产 PG 版本/参数（lock_timeout、statement_timeout、max_locks_per_transaction） | **未验证** | 沙箱为 PG18.7；生产需核对 |
| 备份可恢复性 | **未验证**（本 RUN 未触碰生产备份） | 执行前必须演练 |
| 新旧代码混合窗口的真实流量 | **未验证** | 建议停旧启新，避免混合 |

---

## 10. 建议与需属主决策

1. **若生产表规模在阈值内**：按 §8 维护窗口执行 320；这是最简单、风险可控的路径。
2. **若超过阈值（>5M 行或 >2GB）**：不建议直接执行 320 的一次性 CHECK + 回填。可选：
   - **A（推荐，需 owner 决策）**：在首次生产部署前把 320 改写为两阶段形态——`ADD COLUMN` + `ADD CONSTRAINT ... NOT VALID`（短锁），分批回填，最后 `VALIDATE CONSTRAINT`（SHARE UPDATE EXCLUSIVE）。因为 320 尚未在任何生产环境应用，此时修改迁移不构成“已发布迁移不可变”问题；需要重新过迁移评审与演练。
   - **B**：接受更长停机窗口，直接跑 320；窗口按生产实测规模放大。
3. **无论哪条路径**：迁移与代码发布必须同窗口；混合窗口会留下 `(NULL,NULL)` 的 sticky admin，切流后需按 §6 审计清理。
4. 属主决策（2026-12-09）：**选 A——维护窗口直接执行 320**。仍须完成生产规模只读采集、备份恢复演练、无长事务确认；本 RUN **不执行**生产迁移。

---

## 11. 伴随迁移 00000321（P10 通知表）

- 文件：`00000321_enterprise_user_notice.{up,down}.sql`。
- 内容：新建 `enterprise_user_notice`（per-user 通知，FK `user.id ON DELETE CASCADE`；`kind/title/body/detail/created_at/seen_at`）+ 未读部分索引 + user 索引 + `GRANT`。
- 锁影响：**只锁新表**；`CREATE TABLE` 的 FK 会对 `user` 取短暂的 `SHARE ROW EXCLUSIVE`（持有到本文件 COMMIT，秒级），不扫描 `user` 行；不触碰 `organization_member`。
- 顺序：320 → 321（各自单文件事务；若 321 失败，320 已提交、321 ledger dirty，按 §7.2 恢复）。
- down：`DROP TABLE`，**通知历史丢失**；与 320 down 同窗口处理。
- 生产规模：无需按 320 的窗口评估；只要 `user` 表无长事务即可。仍建议与 320 同一维护窗口执行。

---

## 附录 A · 复现方式（本 RUN 实际使用，未提交到仓库）

1. `inttest_marker_db:provision(#{env_prefix => <<"INTBE02_INTTEST">>, migration_target => 319, connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}})` 建一次性库并迁到 319。
2. 用同一连接执行 `erlang_migrate:up/1`、`down(Conf,1)`、`up/1`，逐步断言列/表/索引/约束。
3. 第二个连接 `BEGIN; SELECT 1 FROM organization_member LIMIT 1;` 持 AccessShareLock，再跑 `up` 验证 55P03 与 dirty。
4. `force(Conf,319)` 后重跑 `up` 验证恢复。
5. 合成规模：独立 scratch 表 + `generate_series`，同一事务内执行加列/CHECK/回填，`\timing` 记录。

> 复现脚本为临时 eunit 模块，运行后已删除；本文件保留其输出与步骤，避免把一次性夹具留在产品测试面。

---

## 12 · 最终部署检查表（Final-Closeout 2026-12-09 校准）

> 本检查表为生产执行 320→321 的唯一验收口径；逐项勾选留档于部署工单。
> 决策锚：RR-D07 RR-DEC-05（方案 A：维护窗口直接执行）；冻结决策不因本表改变。

### 12.1 窗口前（T-1 天）

| # | 检查项 | 通过标准 | 方法 |
|---|---|---|---|
| P1 | 生产规模只读采集 | `organization_member` 行数/大小记录在案；>5M 行或 >2GB → 停，回报属主（§10） | §8.1 #3 SQL |
| P2 | 备份 + 恢复演练 | PITR/逻辑备份在演练库恢复成功；`schema_migrations` 与行数对得上 | §7.1 |
| P3 | 前置版本 | `schema_migrations` = 319,false；history 与上一致、无乱序 | §8.1 #1 |
| P4 | C2C 触发器后置校验依赖 | 3 个 `trg_00_c2c_order_guard` 在位（否则 migrate 收尾报错） | §8.1 #2 |
| P5 | 长事务/并发迁移 | 两个查询均空 | §8.1 #4/#5 |
| P6 | admin 基线 | 记录 admin 总数 A 与 `(admin AND role_source_kind IS NULL)` 数 | §7.1 |

### 12.2 窗口中（冻结 OA 写入后）

| # | 检查项 | 通过标准 |
|---|---|---|
| W1 | 迁移命令单实例执行 | 日序 `applying up 320 → applied up 320 → applying up 321 → applied up 321 → all migrations applied` |
| W2 | 55P03/statement_timeout | 出现即中止：**不清锁、不重试**，按 §7.2 决策树处理（320 与 321 分别判定：320 失败 schema 应仍 319；321 失败 320 已提交、ledger dirty=321，先验表存在再 `force(320)` 重跑） |
| W3 | 320 专属断言 | §8.3 主块：NULL-admin=0、local=admin 基线 A、grant/pending_link=0、§4.1 结构断言全过 |
| W4 | 321 专属断言 | §8.3 321 块：表/两索引/`ck_eun_kind`/v5_app_runtime 三项授权全过 |

### 12.3 窗口后（解冻前）

| # | 检查项 | 通过标准 |
|---|---|---|
| F1 | 版本口径 | `schema_migrations` = **321,false**（历史文本「320,false」已由 Final-Closeout 校正废止） |
| F2 | history | 含 320+321、无乱序 |
| F3 | 应用冒烟 | 短信登录成功；企业上下文可读；OA 目录只读探测；INT-57 合成单条 `link_required`；登录响应 `enterprise_notices` 在线（空列表可） |
| F4 | 解冻 + 观察 | 解冻 OA 写入，观察 30 分钟；`int02_mapping_burst` 等企业安全计数器在 `/metrics` 可见 |

### 12.4 失败恢复速查（320 与 321 分别覆盖）

| 失败点 | schema 实态 | ledger 实态 | 恢复动作 |
|---|---|---|---|
| 320 任一语句失败/超时 | 仍 319（事务回滚） | 320 dirty | 根因修复 → 验 schema 未变 → `force(319)` → `up` |
| 320 COMMIT 后 ledger 更新失败 | 可能 320 | 320 dirty | 先验列/表：存在 → `force(320)`；不存在 → `force(319)` → `up` |
| 321 失败/超时 | **320 已提交**（各自单文件事务） | 321 dirty | 验 `enterprise_user_notice` 不存在 → `force(320)` → `up`（320 无需重跑） |
| 321 COMMIT 后 ledger 失败 | 可能 321 | 321 dirty | 表存在 → `force(321)`；不存在 → `force(320)` → `up` |
| 启动即 dirty | 未知 | dirty | **HARD_STOP**：人工验 schema 后按上表处理，禁止直接 up |
| down 320/321 | — | — | 会丢 grant/pending-link/notice 数据；仅停机+接受丢失时执行，优先 PITR |

### 12.5 本次（Final-Closeout）未做、仍属生产前置的项

- 生产只读规模采集（§12.1 P1）与备份恢复演练（P2）未执行——**生产迁移 BLOCKED_RELEASE**。
- 本 RUN 未连接生产库、未执行生产迁移；上表全部为文档/沙箱级校准。
