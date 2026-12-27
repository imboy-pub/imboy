# PG30 core acceptance

This suite is for **disposable synthetic IMBoy/PG18 fixtures only**. Do not connect it to a shared development or production database. It exercises six families (C2C, C2G, durable S2C notification, Action, device ACK, revoke/delete), not the complete product matrix. It does not prove Widget, Bot/Agent, E2EE, OA integration, RTC media or physical devices.

- Provision a new loopback-only node and PG18 fixture; run the documented resource-isolation check before Compose starts. PG must publish only its 5432 on the chosen unreserved IPv4 loopback port, restart policy `no`. Use a unique owner label `org.imboy.pg30.owner` and owner-prefixed named volume, not a bind mount. The synthetic test and application pool roles must be able to read the PG18 system ID. Keep synthetic credential files permission-restricted and outside the checkout.
- Migrate the fixture with the candidate, load `fixture_seed.sql` and mint local device-bound tokens. Use a fresh evidence directory per run. Run the 95s short profile and the negative controls before requesting a formal window. With a frozen release, supply both `--candidate-tar` and operator-reviewed `--candidate-sha256`; the runner compares runtime BEAMs to that archive.
- For the formal run use the controller's `run --profile long_default` with `--confirm-long-outage` only after explicit authorization, passing `--sign-key-file` for native-signed synthetic requests, `--pg-owner`, `--pg-container` and the full `--pg-container-id` plus the concrete fixture endpoint, node, EPMD port and credential-file arguments from `run --help`. It binds Docker's immutable ID, loopback publication and PG system ID to the backend's live pool. It reconnects only to that fixture; the stop and restore use the immutable container ID under a local lock. Check whether the isolated fixture is running after a process/host interruption.
- PASS needs at least 1800s of consecutive PG no-response samples (every gap <6s), actual sends and completions within the confirmed window, complete session and peer lease evidence, no pending operations before restart, healthy PG and candidate recovery, and full projection reconciliation within 600s of actual PG SQL readiness. Controller output is core acceptance only. `reconcile-rerun.json` is diagnostic and does not replace original `reconcile.json` or the run receipt.

The separate RTC sidecar observes signed signaling from a distinct synthetic pair during an already authorized core run; it does not control PostgreSQL and is never RTC media evidence.

- Isolated nodes named `pg30…@127.0.0.1` use the existing protocol: start the sidecar, wait for `armed.json`, then start the controller in the same 75-second handoff.
- A disposable lab release installed with a `prod_<sha9>@127.0.0.1` name must instead use a two-way handoff on the same host/monotonic clock. Both processes use the same fresh private sibling directories and exact run ID/profile, node, unreserved HTTP/WS loopback port, full PG container ID, `--pg-owner`, and independently reviewed `--rtc-release-manifest` plus `--rtc-release-manifest-sha256`. Use the T6 packaged candidate JSON (`profile=pro`, full `backend_head`, `archive_sha256`, all nine `archive_beam_sha256`). Provide its matching archive SHA to both, archive tar to the controller. For legacy single-source releases, the installed release root must already have the authoritative 40-hex-plus-newline `etc/source-head`; absent or mismatched metadata refuses the test.
- The historical PG30 pair is tied to migration 398. The prospective main integration uses `00000411_msg_journal_projector_owner` after main's 410. Its SQL bytes match the final 398 pair, but its migration identity differs. Keep the historical archives, pins and receipts with their original 398 identity. The formal source freeze requires the reviewed 410/411 migration corpus. The formal lane requires `PG30_FORMAL_PAIR=411-v63`, native build format `PG30_WIP_411`, and 411 on the same candidate, migration, dual-slot and T6 bindings. Historical 398 evidence cannot satisfy these gates. The reviewed 411 source and archive pins must be supplied before scheduling the formal job. Databases that already exercised an experimental 398 require a separate adoption or reset decision before applying the 411 introduction migration.
- For each reviewed V5.3 source worktree use `wip398.py freeze --repo BACKEND --journal JOURNAL --approved REVIEWED_UNTRACKED_PATHS --output NEW_TAR --formal BACKEND_SHA JOURNAL_SHA PRO_SHA256`. Supply the slot's full reviewed HEAD, the same full Journal HEAD and independently approved raw feature manifest digest for both slots. The source check validates the generated Erlang inputs before writing. The result is SOURCE_ONLY. Archive hashes, bases, shared inputs and controller pins still require review before native use. Omitting `--formal` retains the original fixed-base freeze.
- In the dedicated formal native job, run the existing verified x64 build first. Then use the normal `dualslot_x64.py` invocation with `--prepare-formal-review`. The flag requires a full rehearsal and revalidates both PASS receipts against the same pair and owned PG before writing the private T6 archive and pending JSON under `PG30_ROOT`. Keep these private outputs available to the independent reviewer. The standalone `ci_wip398.py --prepare-formal-review` uses the same receipt gate with `PG30_EVIDENCE` set to the dual-slot output directory. Both entries require the owned fixture location in `PG30_OWNED_DIR` and perform no PG outage.
- For the V5.3 formal migration 411 / Journal v63 pair, the node suffix identifies the naming base. Verify the live `etc/wip398.json`, slot descriptor, manifest and loaded BEAMs against the reviewed pair. Both original build receipts must specify Pro. Before freezing either source, obtain the approved Pro product feature manifest with RTC enabled and regenerate the compiler inputs with the repository feature generator. Pin the SHA-256 of the exact `config/product-feature-manifest.json` bytes as `PG30_PRO_MANIFEST_SHA256` in the trusted formal job. The native builder checks these bytes before compilation. The verifier checks both generated Erlang inputs and reads the feature hash and feature list from each packaged `imboy_feature.beam`. The private archive and pending JSON produced by `ci_wip398.py --prepare-formal-review` require independent T6 review. Supply the approved JSON digest as `PG30_T6_REVIEWED_SHA256` through the trusted formal job configuration, separately from the package and CLI inputs. Never populate it from the preparation step. Each formal admission checks the exact bytes and records the digest in the final proof. The digest alone cannot establish reviewer identity or authorize a PG outage.
- Start the sidecar and wait for `waiting-for-core.json` (not `armed.json`). Start the controller with `--rtc-production-sidecar <sidecar-evidence-dir>` and the normal isolation and authorization flags. It proves PG ownership and local application pool identity, exact `/readyz` node, full live release commit and frozen loaded BEAM hashes before emitting `pg_target_bound`. Only that matching event allows the sidecar to read its synthetic credentials and do the signed baseline; both pongs plus the existing offer/answer and candidate assertions are still required. The controller may start its schedule only after the matching `armed.json`; the entire rendezvous is bounded to 76 seconds. Invalid core proof permits no sidecar credential read or signed probe. A missing, mismatched or late arm prevents the controller from starting its business schedule or touching PG availability. Never aim this option at a deployed production service.

### Mandatory HTTPS/WSS for the exact owned prod-shaped rehearsal

This mandatory test transport is not production configuration. A prod-shaped core/RTC invocation with either CA option absent, plaintext endpoints, or no same-run binding fails before reading credentials, connecting or accessing PG. Use only the already guarded same-run core/RTC rendezvous above, under its existing run, archive, full live release commit, signed bench clients and owned PG requirements. Use an isolated TLS listener with an IP SAN exactly 127.0.0.1 (not a DNS SAN, CN, localhost alias, or another loopback address). Use a dedicated, single self-issued CA PEM with CN IMBoy PG30 <owner>, exact reviewed bytes, and a leaf issued by that CA. Both programs take --loopback-tls-ca and --loopback-tls-ca-sha256; pin the reviewed CA file rather than placing it in the OS trust store. Do not supply a CA key or use a web, SMTP or production CA.

The core caller also supplies --http-base https://127.0.0.1:<port> and --ws-url wss://127.0.0.1:<port>/api/v1/ws; RTC derives both from its --port. The port must be the same unreserved lab port (never the PG port). Paired trust is part of the ready/armed evidence and the recovery receipts. No redirect, proxy, implicit CA, fallback connection, or relaxed hostname check is allowed. The HTTP ready probe and signed offline reads/ACKs use the same verified trust and refuse before emitting signed HTTP headers if verification fails. Secure runs keep the exact in-run reconciliation; the standalone plain reconcile command may not relabel their evidence. Older explicit non-prod direct plain lab commands (such as pg30…@127.0.0.1) remain available; they also cannot proxy or redirect a signed WS handshake. For an old plain QA fixture formerly named prod_…, provision a new explicitly non-prod lab or use a dedicated IP-SAN TLS fixture. Do not rename an existing installed release or Journal store to evade the rule. Historic evidence remains tied to its original name and transport.


Offline tool checks: `python3 -B test/scripts/test_pg30v52_controller.py`. The two shell wrappers expose the short and negative profiles; their explicit fixture name, full ID and unique evidence directory are required. Set `PG30V52_NODE` to the isolated release node and pass non-default ports, URLs and credential-file paths as additional flags.

## P02 — 单一投影所有者基线红测

按 [P01 合同](../../../../docs/engineering/pg30-projection-ownership.md) 分别观察 OWN-08、OWN-09 的旧接口。两项均为独立诊断，不接入正式窗口。以下从 Backend 仓根执行，两条测试命令分别读取退出码。

```bash
suite="$PWD/test/acceptance/delivery/pg30v52"
bash "$suite/owner_pg_red.sh"
echo "PG rc=$?"
(
  tmp=$(mktemp -d) || exit 2
  trap 'rm -f "$tmp/imboy_journal_wal_machine.erl"; rmdir "$tmp"' EXIT
  git -C ../../imboy-journal show d42b0928c64e9d2f778400c574891b42493c0c12:src/imboy_journal_wal_machine.erl > "$tmp/imboy_journal_wal_machine.erl" || exit 2
  escript "$suite/owner_journal_red.escript" "$tmp/imboy_journal_wal_machine.erl"
)
echo "Journal rc=$?"
```

PG 只使用本机已有的 Docker 镜像 imboy/pg18:3.7.0-2、独占临时文件系统和容器内 Unix socket。Journal 只在本地 VM 中运行固定源码。蓝 41、绿 42 是测试调度标签，当前产品没有对应的权威代次。只在退出 1 且存在明确的旧写入成功证据时判红。其他异常、超时或源码漂移均视为无法裁决。

修复后必须在真实授权交接下补验当前代成功、旧代明确拒绝、业务副作用和双端位置保持不变。改动源码导致提取失败或旧命令无法构造，均不能算通过。

### 迁移 398 远程投影交接联测

当前源码仅用于新建的隔离库。旧候选的 398 不含续租证明，已应用旧版的库不能靠相同版本号证明兼容，也不得直接重放迁移。新建库在启动时设置 `track_commit_timestamp=on`，联测脚本仅为一次性容器开启它。未开启时拒绝同代续租，已续租记录缺少可验证的提交时间时也拒绝写入和确认。控制器须在租约到期前使用原计划调用 `msg_journal_grant_coordinator:renew/3`，TTL 从数据库当前时间计算，不能缩短截止时间。超时后先核对双端状态，过期必须冻结并换代。

从 Backend 根目录运行，参数指向已经执行过 `rebar3 as test compile` 的 Journal 工作树。先编译 Backend，激活包含 `scripts/ci/pg30-v53/live_requirements.txt` 依赖的 Python 环境。需要本地 OpenSSL、OTP 和已有 Docker 镜像 `imboy/pg18:3.7.0-2`。

```bash
bash test/acceptance/delivery/pg30v52/owner_remote.sh "$JOURNAL"
```

脚本在回环地址上运行一次性 PG18、独立单成员 Ra 和两个投影进程所在的独立 BEAM。仅对测试证书角色显式开放 `projection_progress` 和 `projection_submit`，已有角色默认权限保持不变。签名根仅用于新建的测试存储。控制器将授权计划绑定到运行中的实例，五个连续代次完成两轮蓝绿往返。每个阶段核对错误安装、非所有者拒绝、实际写入连接、同事务回执和 Ra 位置。

`REMOTE_SIGNED_HANDOFF_OK` 覆盖隔离库中的 msg_store_staging、企业已读 msg_read 与 bot_delivery 入箱、首次入箱失败回滚、重试和重复投影。核对事务号及检查点，不启动投递器。原生双制品和完整 OWN-01 至 OWN-16 仍须独立取证。禁止向已有 Ra 存储直接切换机器版本。

### PG30 migration 398 — uncommitted build inputs

Use `scripts/ci/pg30-v53/wip398.py` from the reviewed controller checkout.
This lane binds the two base commits named in `BASES` and the working bytes
(including staged and unstaged changes). The private approval file lists each
reviewed untracked file on its own line as `imboy/<path>` or `journal/<path>`.
Ignored files and Git metadata are excluded. Keep the archive outside both
repositories. The archive contains source and is not a public CI artifact.

```bash
python3 -B scripts/ci/pg30-v53/wip398.py freeze --repo "$BACKEND" --journal "$JOURNAL" \
  --approved "$REVIEWED_PATHS" --output "$ARCHIVE"
# On the trusted Ubuntu 24.04 x64 Actions runner, with the independently approved freeze digest
python3 -B scripts/ci/pg30-v53/wip398.py build --archive "$ARCHIVE" --sha256 "$FROZEN_SHA256" --out "$NEW_OUT"
# For later verification keep the complete output and the trusted build receipt separately
python3 -B scripts/ci/pg30-v53/wip398.py verify --out "$NEW_OUT" --sha256 "$FROZEN_SHA256" \
  --manifest-sha256 "$BUILD_MANIFEST_SHA256"
```

The Journal source comes from the archive through erlang.mk's local copy
method. The checked-in dependency pin is unchanged. The WIP receipt has no
commit release identity. The legacy 397 workflow, commit-derived deployment
names and publisher remain separate. A verified build proves SQL inclusion
through 398 only. Applying the migrations on the owned PG fixture, proving the
runtime identity, dual-slot rehearsal and business acceptance remain separate gates.

### Frozen WIP398 Actions lanes

The historical native-r2 lane used one archive. Dualslot-r5 binds two private
archives with common Journal base `b6174e0b8`. Local commits and rebases
do not update either frozen candidate.

| Actions secret | Content | SHA-256 |
| --- | --- | --- |
| PG30_WIP398_BLUE_ARCHIVE_URL | Blue, historical 9788374e9 delta on d1190f3f9 | d5ee01bc32bbcd82774bc753c81e42400650e302a0797c2793ef98618e9222b1 |
| PG30_WIP398_GREEN_ARCHIVE_URL | Green, Backend d1190f3f9 | 82fe5768d9150f17343c21c07013add796dda8550a181dca2e76593fd0e85f69 |
| PG30_WIP398_BASES_URL | Historical Git objects | ea1ec7c79c96043883a9fc27b4cbbbc1c7d325c979c2cd42ed867771c021ad9d |

Use temporary read-only HTTPS URLs. Keep downloads outside the repository
and public evidence. The isolated controller must directly inherit the pinned
public parent and match the reviewed PG30_WIP398_CONTROLLER_TREE variable.
Only a separately authorized first push to a fresh dedicated ref may run.
Retain both first-push and attempt checks when updating the ref and tests.
Verify both builds, shared migration 398, runtime identities, in-flight ACK
and exclusive ownership. Neither lane starts a short or formal outage.

The r5 owner gate uses a separate disposable database and fresh Ra storage.
Its ephemeral authority and mTLS role are confined to that fixture. The gate
checks slot-specific Backend code against a shared verified Journal. Its receipt
does not attest all OWN cases or grant authority to the non-stop rehearsal.

The paired rehearsal uses a separate ephemeral Ed25519 root for a fresh v63
store. Its domain binds the owned PG fixture and the verified pair receipt.
The controller installs grants only for the Alice/Bob C2C partition, checks
the live actor, generation and handoff on both slots against the plan and PG,
and removes the private grant directory after the slots stop. Legacy runs
keep v62. Never reopen a v62 data directory under the v63 machine. A successful
handoff does not establish lease validity at Ra application time.

### 旧版 398 升级演练

从 Backend 根目录执行 `bash test/acceptance/delivery/pg30v52/owner_upgrade.sh`。需要本机旧提交对象和本地 PG18 镜像。演练在禁网临时库执行旧版 398，写入决策，验证活动分区、脏版本、触发器缺失保护及重复执行拒绝，核对冻结记录未改动，再换代、续租、连续写入。

`scripts/ops/migration/upgrade_owner398.py` 从标准输入读取旧迁移原文，核对新旧摘要后仅向标准输出生成事务 SQL。仅适用于已核实双端冻结、停止写入并完成备份的旧 398，SQL 只检查 PG 端。升级保留版本号与历史回执，不代替 Journal 对账。失败须检查事务结果，禁止直接重放 398 或对有历史记录的库执行 down。演练不授权部署。
