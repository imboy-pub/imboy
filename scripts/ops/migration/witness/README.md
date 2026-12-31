# 迁移 413 的成员回执 / Member receipts for migration 413

三成员 Journal 内部使用可信 Erlang 分布。独立 Backend 通过现有 mTLS 传输连接，按客户端证书指纹显式授权 projection_witness、projection_binding、projection_progress。新协议仅用于启用 projection_deadline 的裁决状态机。升级期间暂停发布，确认全员构建一致并已应用 Ra 版本 66 后才开放。禁止直接替换旧 WAL 状态机或热替换已固定的版本模块。

1. DBA 使用目标 PostgreSQL 18 的 PGXS 和 OpenSSL libcrypto 编译本目录。用 `make PG_CONFIG=/path/to/pg_config` 构建，在隔离环境审核后由 DBA 安装同一目标的模块。迁移 411 和 413 已应用且存在 v5_fn_owner 时，使用 psql 执行 install.sql。脚本不会覆盖同名函数。安装后以同一超级用户执行 vector_check.sql（单事务内完成并回滚，不保留数据），要求输出 `witness_vector=OK`：它用与 `test/msg_journal_witness_vector_tests.erl` 相同的固定向量，验证 `fn_witness_quorum` 重建的 imboy-terminal-v1 消息与 C 校验器一致。CI 原生构建在发布方根内用同一 PGXS 编译并把 .so 随 payload 装入镜像，迁移后由迁移步骤执行 install.sql 与 vector_check.sql。
2. 从独立批准的部署清单向 enroll.sql 提供 psql 变量 consumer、partition、deployment、tenant、lineage 和四个 32 字节十六进制公钥 authority、member_a、member_b、member_c。每个分区一次，禁止从运行时响应学习公钥。密钥轮换需另行审批。
3. 以独立批准的 projection_authority 根对 term_to_binary({imboy_inventory_v1,Root,Pins,Keys},[deterministic]) 签名。各节点 imboy_journal.member_receipt 提供 member_pins、recovery_keys、inventory_signature 和本节点 sign/1。Backend 的 imboy.projection_supply 使用同一清单与签名，另提供根 signer/1 和 connections/0，返回 {ok,WriterPid,ReaderPid}，使用不同权限连接。projection_controller 和 supervised_projection_controller 均配置为 msg_journal_projection_supply。仅用受信启动配置注入回调，禁止记录私钥。
4. 在已有控制器供应的上下文中提供 member_pins（Ra server ID 到公钥的映射）及 recovery_keys（明确授权的消费者和分区列表）。协调器按键轮询未决状态和已终结但未解围的状态。新发布需要三个兼容成员，恢复需要两个有效签名。数据库、签发或多数派不可用时保留未决状态，禁止手工清除围栏。

Journal uses trusted Erlang distribution internally. Explicitly grant projection_witness, projection_binding and projection_progress to the standalone Backend certificate fingerprint over mTLS. Pause publication until all three builds agree and Ra has applied version 66 on the deadline-enabled decision machine. Never replace a legacy WAL machine or hot-swap a pinned implementation.

1. Build with the target PostgreSQL 18 PGXS and OpenSSL libcrypto using `make PG_CONFIG=/path/to/pg_config`. After isolated review, the DBA installs the matching module and runs install.sql with psql after migrations 411 and 413 and provisioning v5_fn_owner. Existing functions are never replaced. Then run vector_check.sql as the same superuser (one transaction, rolled back, no retained data) and require `witness_vector=OK`: it replays the fixed vector of `test/msg_journal_witness_vector_tests.erl` through fn_witness_quorum and the C verifier. The CI native build compiles the module with the same PGXS inside the publisher root and ships it in the payload image, then runs install.sql and vector_check.sql from the migration step.
2. Supply enroll.sql with psql variables consumer, partition, deployment, tenant, lineage and four 32-byte hex public keys authority, member_a, member_b and member_c from an independently approved inventory. Enroll each partition once. Never learn pins from replies. Review rotations separately.
3. Sign the deterministic Erlang encoding of {imboy_inventory_v1,Root,Pins,Keys} under the approved authority. Supply member_pins, recovery_keys and inventory_signature to both imboy_journal.member_receipt and imboy.projection_supply. Inject node sign/1 on Journal, authority signer/1 and connections/0 returning {ok,WriterPid,ReaderPid} with separate roles on Backend. Set both projection_controller and supervised_projection_controller to msg_journal_projection_supply. Never log private keys.
4. Supply member_pins (Ra server IDs to public keys) and recovery_keys (authorized consumer/partition pairs) in the existing controller context. The coordinator polls pending and unreleased terminal states. Publication requires three compatible members. Recovery needs two valid signatures. Preserve unresolved fences during outages.

### 上线前清单核验 / Inventory preflight

使用独立批准的 Root，在 Backend 离线调用 `msg_journal_projection_supply:verify_inventory(Root,Pins,Keys,Sig)`。仅接受 `{ok,Hash}`，Hash 是已签名字节的 SHA-256。签名覆盖域、根公钥、三个不同节点的成员标识及公钥映射、按原顺序排列的恢复分区。禁止复用根公钥作为成员公钥。成员回执能力 v2 通过 mTLS 或本地分布返回同一清单摘要，缺失或不匹配时拒绝新发布。先升级三名成员，再切换 Backend。旧版仅返回公钥集合，不能与新版混用。

Verify the public inventory offline with the independently approved root. Require the exact signed mapping and ordered recovery scope on all members and Backend. Upgrade all three members before enabling the new Backend. A key list without the v2 inventory digest cannot authorize publication.

### 本机签名模块 / Local signing modules

在受信任的发布配置中，Journal 的 `member_receipt.sign` 可设为 `{module, MemberModule}`，Backend 的 `projection_supply.signer` 和 `projection_supply.connections` 可分别设为 `{module, AuthorityModule}`、`{module, ConnectionModule}`。这里的模块名由部署方固定，不能从请求或清单生成。使用现有本机密钥管理实现提供以下回调。

- `MemberModule:sign_member(Bytes)` 仅使用本成员密钥。
- `AuthorityModule:sign_projection(Bytes)` 使用独立授权根。两者均返回原始 64 字节 Ed25519 签名，不输出密钥。
- `ConnectionModule:projection_connections()` 返回两个独立角色连接 `{ok,WriterPid,ReaderPid}`。按既有配置指定 `projection_grant_provider=msg_journal_grant_coordinator`。

先在各 Journal 节点调用 `imboy_journal_member_receipt:preflight({Cluster,node()})`，在 Backend 调用 `msg_journal_projection_supply:preflight()`。四方必须返回相同的 `{ok,Hash}`。预检用随机挑战核对签名，不创建 PG 连接。运行时另核对 PG 角色、登记公钥、Ra 有效版本、投票成员和 mTLS 身份。恢复阶段只汇总同一签名清单、同一语句摘要的票。任一处不匹配时保留未决，修复原供应后由协调器重试。旧版回执没有清单摘要，不能混用。不要使用插件、T6 或 TLS 密钥替代签名根。

Use fixed local module references in trusted release configuration only. Implement sign_member/1, sign_projection/1 and projection_connections/0 with the existing key and database providers. Compare all four preflight digests before enabling publication. These checks never open PG connections and do not replace live checks. Only matching inventory votes count on recovery. Leave unresolved slots pending until the original supply is restored.

### 本机文件与独立登录 / Local files and dedicated logins

从本次 Journal 版本构建两个发布包。独立 Backend 只装载 Journal 的签名模块，不启动本地 Ra。下表给出可选的本机供应实现，保持默认关闭。每个角色只挂载自身文件，目录由部署方控制，不允许不受信任的写入。所有路径均为绝对路径，使用单一硬链接的普通文件，权限 0400 或 0600，不使用符号链接。

| 配置位置 | 值 |
| --- | --- |
| 每个 Journal 的 imboy_journal.member_seed_file | 本节点独有的 32 字节原始 Ed25519 种子文件路径 |
| 每个 Journal 的 member_receipt 映射中的 sign | `{module,imboy_journal_local_signer}` |
| 仅 Backend 的 imboy_journal.authority_seed_file | 独立的 32 字节原始投影授权种子文件路径 |
| Backend 的 imboy.projection_supply 映射中的 signer | `{module,imboy_journal_local_signer}` |
| 同一映射中的 connections | `{module,msg_journal_projection_pg}` |
| Backend 的 imboy.projection_pg | 见下方配置结构，替换示例路径和名称 |

```erlang
{projection_pg, #{
    socket => "/run/postgresql/.s.PGSQL.5432",
    database => "example_db",
    writer => {"example_writer", "/run/credentials/projection/writer.pass"},
    reader => {"example_reader", "/run/credentials/projection/reader.pass"}
}}
```

密码文件为无换行的单行原始字节。仅支持本机 Unix socket 和 SCRAM-SHA-256。DBA 分别预置两个无管理权限的 NOINHERIT 登录，分别只授予 imboy_journal_decision_coordinator、imboy_journal_decision_reader，SET TRUE、INHERIT FALSE、ADMIN FALSE。保留两角色 NOLOGIN。禁止额外角色和对 public.msg_journal_* 表或列的直接写入权限。不要使用超级用户、共用应用连接池或信任认证。连接工厂在协调器启动时验证权限，预检不代替实连。登录、凭据和授权均不由启动代码创建。

先独立签审公开清单，再检查四方预检摘要。当前运行时签名模块不签清单。连接断开时回收配对连接，受监督协调器重新检查身份和权限，并依据已登记分区恢复待决见证。不会凭空重建新租约或授予写入权限。新授权仍需可信控制器提交已托管的交接计划。

Build both releases against this Journal version. Mount only each process's own protected files. Use raw 32-byte seeds, separate SCRAM logins and local Unix sockets. Keep the inventory approval outside the runtime signing API. Validate all four preflight digests and both live DB sessions. Recovery reconciles pending witnesses without manufacturing a new grant.

### 单分区授权托管 / Single-partition grant escrow

当前控制器每个投影实例托管一份计划。由部署方先取得已启动 projector 的实际 instance 和 consumer_id，独立批准计划并按敏感凭据保护含授权能力的计划原件。不得提交计划原件。使用本地受保护的 0400 或 0600 普通文件，绝对路径，不使用符号链接。控制器启动前通过受信配置提供 `imboy.projection_plan`，值为 `#{file => AbsolutePath, sha256 => Digest}`，Digest 是整个文件的原始 32 字节 SHA-256。未配置时不自动授权。若投影实例在应用启动后才确定，先保持未授权，签审完成后由部署方加载配置并受控重启供应控制器，保持 projector 实例不变。

- 文件为 64 字节 Ed25519 签名紧接签名原文。原文是 `term_to_binary({imboy_plan_v1,InventoryHash,{Consumer,Partition},Previous,Next,TTLms},[deterministic])`。InventoryHash 必须匹配本次连接上下文和签名清单，分区必须在 recovery_keys 内。运行时签名模块不签发托管计划。
- Next 和非 none 的 Previous 只含 authority、instance、epoch、handoff、capability 五个键。authority 必须等于根配置。首次安装 Previous 为 none。交接只能递增一代并更换交接标识及能力凭据。TTLms 在 1 至 3600000 之间。
- 协调器重新连接时按原计划安装，成功后每约三分之一租期核对并续租。不能通过重读当前 PG 持有人来构造新授权。文件、摘要、清单异常时停止授权尝试的推进并保留原门禁，恢复相同输入后重试。投影实例改变时必须重新审批，禁止复用旧计划。
- `msg_journal_projection_supply:plan_status()` 仅提供最近一次协调结果。写入资格仍以当前投影 PID、PG 租期和 Ra 状态为准。已过期的租约不保证可同代恢复。

Pin one private, externally signed plan per running projector instance. Use the complete file digest and the exact inventory digest. Restore only the same approved plan after a coordinator restart. A new projector identity requires a new approval. Plan status never authorizes writes.

安装前可在已启动的 Backend 本地执行 `msg_journal_projection_plan:preflight().`。成功仅返回已核对的清单与计划 SHA-256 原始字节。它使用配置中的公钥核验签名、分区和当前 projector 身份，不调用签名器、不连接 PG、不安装或续租。返回 `{error,unconfirmed_plan}` 时先核对供应与实例。结果只代表采样时刻，不能替代真实安装、写入资格和恢复验证。
