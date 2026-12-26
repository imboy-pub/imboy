# WebSocket 协议契约（三端镜像基准）

> 定位：三端（Erlang 后端 / Flutter / JS SDK）协议常量的**单一对照基准**，防止漂移。
> 本文是速查契约表，不重复 API 用法（见 [websocket-api-2.md](./websocket-api-2.md)）
> 与帧格式设计（真源 [`api/proto/`](https://github.com/imboy-pub/imboy/blob/main/api/proto/README.md)，实现 `src/lib/imboy_frame.erl`）。
>
> 最后更新：2026-12-05（补登 `sync_resp` 存储故障形状）

---

## 连接入口 / Connection

当前路由为 `/api/v1/ws`。握手使用有效 access JWT：优先读取 `Authorization`
Bearer 头，缺少该头时才读取 query `token`。`Sec-WebSocket-Protocol` 必须提供支持的
编码名（`imboy.v2` / `imboy-protobuf` / `imboy-json` / `text`），不能在此传 JWT。
过期 token 返回 HTTP 401；缺少凭证返回 401。详细握手响应见
[OpenAPI](https://github.com/imboy-pub/imboy/blob/main/api/paths/api/v1/ws/connect.yaml)。
The endpoint requires a valid access JWT and a supported encoding subprotocol.

## 消息可靠性验收合同

四类消息方向的独立接受点、ACK 语义、持久化边界、重试、恢复和当前验收状态见
[四方向消息可靠性合同](./engineering/message-reliability-contract.md)。
该合同复用 `docs/engineering/pg30-t0-inventory.md`，不把历史停库收据自动继承为当前候选 PASS。

## 1. V2 二进制帧格式

```
[Magic:2 = 0x4942 "IB"] [Ver:1 = 2] [Flags:1] [Type:1] [PayloadLen:4 BE] [Payload:N]
```

头部固定 **9 字节**，PayloadLen 为 big-endian uint32，最大载荷 **16 MiB**。

## 2. 帧类型枚举（三端必须一致）

| 区间 | 名称 | 值 |
|------|------|----|
| 控制帧 | heartbeatPing / heartbeatPong / ack / nack / close / error | 0x01 / 0x02 / 0x03 / 0x04 / 0x05 / 0x06 |
| 握手 | handshakeHello / handshakeAuth / handshakeOk | 0x10 / 0x11 / 0x12 |
| 业务 | msgC2C / msgC2G / msgC2S / msgS2C / msgSync / msgTyping / msgRead / msgRecall | 0x20 / 0x21 / 0x22 / 0x23 / 0x24 / 0x25 / 0x26 / 0x27 |
| RPC | rpcReq / rpcRsp（**deprecated**，无落地计划，RPC 语义由信封 `in_reply_to` 承担，见 §9） | 0x80 / 0x81 |

> 2026-07-02 起：`error`(0x06) 已实现——服务端对协议错误（帧解码失败 / 未知帧类型 /
> payload 双路解码失败）回 ERROR 帧，负载为 UTF-8 原因文本（`unsupported_version` /
> `unsupported_frame_type:N` / `payload_decode_failed` / `bad_magic`）；同时
> `imboy_frame:decode` 拒收 `Ver ≠ 2`（`{error, unsupported_version}`，版本协商仍走
> 子协议字符串，帧内版本号为守护断言）。旧客户端对未知下行类型按现有丢弃逻辑处理。

## 3. Flags 位定义

| 位 | 名称 | 含义 |
|----|------|------|
| bit7 | CMP | 载荷 zstd 压缩 |
| bit6 | ENC | 载荷 E2EE（预留） |
| bit5 | ACK | 需要 ACK |
| bit4-3 | DIR | ACK 帧方向：c2c=0 / c2g=1 / s2c=2 / c2s=3 |
| bit2-0 | PRI | 优先级 0-7 |

## 4. 字节序列固化（跨端测试向量）

三端编码必须产出完全相同的字节，守护测试已锁定：

```
heartbeatPing seq=7:
  49 42 02 27 01 00 00 00 02 00 07

ack msgId=0x1234567890ABCDEF (默认方向 C2C):
  49 42 02 00 03 00 00 00 08 12 34 56 78 90 AB CD EF
```

### 4.1 业务消息 ID / Business message identity

- 普通 IM 信封的 `id` / 业务 `msg_id` 是不透明字符串，不能按实体 TSID 解析。
  客户端保留既有 XID；服务端新建 Bot、Agent、MCP、转发与 OA 消息使用
  `elib_uuid:gen_v7/0`（36 字符 UUIDv7，符合现有 40 字符上限）。
- 重试、ACK、引用、历史 ID、指定 ID 和 E2EE 身份绑定沿用原始值；同一流式回复的
  delta、stream_id 与最终消息复用首次生成的 ID。转发创建新消息 ID，保留原 ID 作引用。
- 消息表行主键与客服 canonical `message_id` 仍是实体 TSID；确定性的事件/请求 ID
  不机械替换。严格消息顺序仍由 `conv_seq` 决定，不能从消息 ID 推断。
- staging 完成处理必须以 `Type + MsgId` 精确更新。这用于隔离历史或异常同值，
  不代表允许不同逻辑消息共享业务 ID；本约定不放宽归档唯一约束。

Ordinary IM message IDs are opaque strings: existing client XIDs are preserved, while new
server-authored messages use UUIDv7. Retries, acknowledgments, references, historical IDs,
explicit IDs, E2EE bindings, and stream finalization retain the original identity. Entity row
keys and customer-service canonical message IDs remain TSIDs. Completion is scoped to the
claimed message type and ID; archive uniqueness is unchanged, and `conv_seq` defines order.

## 5. 重试策略（两套语义，勿混淆）

### 5.1 服务端投递重试 — `elib_retry_config.erl`（按消息类型）

服务端「投递消息给接收端 → 等接收端 CLIENT_ACK → 超时重投」的节奏：

| 类型 | 间隔 (ms) |
|------|-----------|
| c2c | `[0, 3000]` |
| c2g | `[0]` |
| c2s | `[0, 5000, 7000, 11000]` |
| s2c | `[0, 1500, 1500, 3000, 5000, 7000]` |
| pull | `[8000, 10000, 20000]` |
| notice | `[0, 5000, 10000]` |

### 5.2 客户端侧重试 — `retry_policy.dart`（Flutter）/ SDK

客户端「发出后等服务端确认」的重试，**独立于服务端投递重试**，不镜像：

| 语义 | 常量 | 间隔 (ms) | 使用方 |
|------|------|-----------|--------|
| 发消息等服务端确认 | `messageSendRetryIntervals` | `[3000, 5000, 10000, 20000]` | Flutter `MessageRetry`、SDK `sendWithAck`（`ACK_RETRY_INTERVALS_MS`） |
| 发 ACK 等服务端 confirm | `ackConfirmRetryIntervals` | `[3000, 5000, 10000, 15000]` | Flutter `AckManager` |

> 历史教训：`ack_manager.dart` 曾误注「服务端统一 2s/5s/7s/11s」、SDK 曾误注「3s/5s/10s 最多 3 次」，
> 实际服务端按类型不同、客户端按语义不同。本次（2026-06-23）已统一到上表。

## 6. WS action 路由（`message_router_logic.erl`）

| 类型 | 支持的 action |
|------|---------------|
| C2C | `message_revoke` / `message_revoke_ack` / `message_edit` / `message_edit_ack` / `message_read` / `message_read_ack` |
| C2G | `message_revoke` / `message_revoke_ack` / `message_edit` / `message_edit_ack` |
| S2C | `pull_offline_msg` / `apply_friend` / `apply_friend_confirm` / `message_revoke_ack` / `message_read_sync` / `channel_*`（`channel_message` / `channel_message_edited` / `channel_message_revoked` / `channel_message_deleted` / `channel_updated` 等，发射点见 `src/logic/channel_logic_notify.erl`）等（完整清单见 Flutter `message_s2c.dart` `switchS2C`） |

> 2026-08-20 核对：历史版本此处列过的 `user_muted`、`c2c_revoke` 在后端 `src/` **无发射点**
> （grep 零命中，撤回实际下发的 action 是 `message_revoke_ack`），不属于现行契约，
> 客户端不应依赖；已从上表移除。

## 7. 三端实现指针

| 端 | 帧编解码 | 重试策略 | 测试 |
|----|---------|---------|------|
| 后端 Erlang | `src/lib/imboy_frame.erl` + `include/imboy_frame.hrl` | `src/lib/elib_retry_config.erl` | `test/lib/elib_retry_config_tests.erl`、imboy_frame 相关 |
| Flutter | `lib/service/protocol/imboy_frame.dart` | `lib/service/retry_policy.dart` | `test/service/imboy_frame_test.dart`、`retry_policy_test.dart` |
| JS SDK | `src/protocol/imboy-frame.ts` | `src/websocket.ts` (`ACK_RETRY_INTERVALS_MS`) | `test/imboy-frame.test.ts`、`test/ack_retry.test.ts` |

## 8. 变更协议

修改任一协议常量前，必须同时更新三端实现 + 三端守护测试，并更新本表的「最后更新」日期。

## 9. 语义类型总表（RPC vs 推送 vs 回执，2026-07-02 新增）

`type` 字段历史上背了方向、类别、响应标记三份职责。自 2026-07-02 起，**响应类消息以可选
顶层字段 `in_reply_to`（= 被响应请求的 `id`）显式标注**；客户端凭其存在即可判定
"这是对我某个请求的响应"，无需为越界 type 值写特判。纯加性，旧客户端忽略零破坏。

> ⚠️ 命名辨析：`in_reply_to`（下行响应，binary=请求 id）≠ `reply_to`（上行引用回复，
> map `#{msg_id, from_id}`）。两者永不混用。
> ⚠️ 生效范围：protobuf 下行经 `to_pb_map` 只保留 schema 字段，`in_reply_to` 当前仅
> JSON 通路生效；proto 增字段需三端同步（待办）。

| 交互 | 请求方 | 响应/推送 | 带 `in_reply_to` | 超时/重试契约 |
|------|--------|-----------|------------------|---------------|
| 发消息（RPC 式） | 客户端 C2C/C2G/C2S 消息 | `C2C_SERVER_ACK` / `C2G_SERVER_ACK` / `C2S_SERVER_ACK` | ✅ | 客户端按 §5.2 `messageSendRetryIntervals` 重发；服务端幂等短路（stage duplicate 只补 ACK） |
| 增量同步（RPC 式） | C2S `sync` | `sync_resp` | ✅ | 客户端自行超时重试 |
| 投递回执 | 客户端 `CLIENT_ACK,type,msgid,did` | `CLIENT_ACK_CONFIRM`（失败为 `CLIENT_ACK_ERROR`） | ✅（ERROR 在请求 id 可知时带） | 客户端按 §5.2 `ackConfirmRetryIntervals` 重发 ACK；**消费语义 per-device**：服务端按 (msg_id, uid, did) 写送达标记（`msg_delivery`），全部活跃设备确认后才清主行 |
| 校验/限流错误 | 任意非法请求 | `ws_validation_error`（S2C + action=错误码） | ✅（请求 id 可知时） | 一次性，无重试 |
| 服务端推送 | —（服务端发起） | C2C/C2G/S2C 下行消息 | ❌（无 in_reply_to 即推送） | 服务端按 §5.1 投递重试，等 CLIENT_ACK |
| 帧层协议错误 | 任意非法帧 | `FRAME_TYPE_ERROR`(0x06) 帧 | —（帧层，无信封） | 一次性，连接保持 |

### 2026-07-02 新增下行 action

| action | 触发 | payload | 消费方 |
|--------|------|---------|--------|
| `message_read_sync` | C2C 已读落库后，同步给**阅读者本人**（含其离线设备，save 落 msg_s2c） | `msg_id` / `peer` / `read_at` | 客户端更新对应会话未读数；阅读设备自身收到时按已读状态幂等忽略；旧客户端按未知 action 忽略 |

### 2026-08-20 补登：channel 下行通知 action（发射点 `src/logic/channel_logic_notify.erl`）

| action | 触发 | payload | 消费方 |
|--------|------|---------|--------|
| `channel_message_edited` | 频道消息编辑成功后通知全部订阅者（save 落 msg_s2c，离线可拉） | `channel_id` / `message_id` / `content` / `edited_at`（⚠️ `edited_at` 为 `elib_dt:now()` 生成的 **RFC3339 微秒字符串**，非整数毫秒，见 api-format.md 时间戳格式一节） | 客户端按 `message_id` 原位更新消息内容与编辑标记 |
| `channel_message_revoked` | 频道消息撤回后通知全部订阅者 | `channel_id` / `message_id` / `revoked_by` / `revoked_at` | 客户端按 `message_id` 将消息置为撤回态 |
| `channel_message_deleted` | 频道消息删除后通知全部订阅者 | `channel_id` / `message_id` | 客户端按 `message_id` 移除消息 |

### 2026-12-05 补登：`sync_resp` 存储故障形状（发射点 `src/logic/msg_c2s_logic.erl` `handle_sync/3`）

群游标鉴权或归档批量查询遇到存储故障时，`sync_resp` 不下发 `results`，payload 改为与
`message_read_ack` 同款的扁平可重试错误：

```json
{"error": "storage_unavailable", "retryable": true}
```

与真空成功（`{"results": []}`，无 `error` 键）严格可区分；客户端**不得**把带 `error` 的
响应当作「无增量」推进游标。纯加性：此前该故障被伪装成 `{"results": []}`。

### 2026-12-11 补登：`schedule_invalidate` 下行 action（发射点 `src/ds/group_schedule_ds.erl`）

| action | 触发 | payload | 消费方 |
|--------|------|---------|--------|
| `schedule_invalidate` | 群日程取消/改期成功后的同事务薄失效事件（用户路径 cancel/update + 管理端 `update_status/2` 两分支；save 落 msg_s2c，离线可补拉） | `schedule_id`（`sched_…` 字符串）/ `group_id`（**十进制字符串**，Web 端 V8 JSON number 会丢 64-bit 精度）/ `action`（`cancel` \| `update`）/ `updated_at`（写后行值，RFC3339，客户端乱序防御比对用） | 客户端**不读权威状态**，按 `schedule_id` 重取 `GET /group_schedule/detail` 并回写本地日程卡 payload；瞬态失败不 ACK（服务端 §5.1 18s×6 重发后转离线补拉逐帧重投），终态（401 族/403 已退群/404 已删除/400）ACK 丢弃。App 端注册为 durable 明列（同 `schedule_remind`），未升级旧端按未知 action 走既有重投/补拉语义，向前兼容安全 |

**已知限制（与 E2EE 限制并列披露）**：journal 熔断群内 `schedule_invalidate` 与取消系统
提示（G）结构性发不出（`msg_journal_c2g_send` 要求单键 payload + auth proof，多键 payload
必 `unavailable`）——熔断群成员卡片经 `GET /msg/history` 读时注入（`schedule_status`/
`end_time`/`schedule_updated_at`）与进聊天页/卡片渲染自愈收敛，无实时事件与系统提示行。

### REST 离线接口的设备维度（2026-07-02，2026-12-05 补注）

> **载荷组合注记（R01-S2C/R01-C2C-MARK 之后）**：带 `did` 的拉取为按设备未 ACK
> 集合语义（`created_at` 时间游标被服务端忽略，晚到旧 `created_at` 行不漏）。
> `has_more=false ∧ total>0 ∧ list=[]` 是**可达组合**，意为「整页被投递过滤或
> 延迟判定，阻塞待重拉」：带 `did` 时阻塞行已在读取时标记（自愈）；无 `did` 的
> legacy 客户端该状态可能持续（服务端有 `*_empty_page_blocked_pending` INFO
> 观测）。客户端不得把该组合当作「已同步完成」而清告警。


`GET /offline` 与 `POST /offline_ack` 新增**可选** `did` 参数：携带时 C2C/S2C 按设备
过滤/标记（配合 `msg_delivery`）；缺省保持按 uid 的旧语义（旧客户端零破坏，但多端
场景存在丢消息风险，客户端应尽快带 `did`）。

### 企业单聊 C2C 帧的会话键（T22）

企业单聊复用既有 C2C 信封与 Journal `message.c2c.accepted` 分区 `c2c:{min}:{max}`，客户端在上行 C2C 帧顶层额外携带可选的一对会话选择键（二者同有同无，个人帧不携带）：

| 顶层键 | 类型 | 说明 |
|--------|------|------|
| `conversation_kind` | string | 固定 `organization_direct`；其他值或缺失配对一律 fail-closed 拒绝 |
| `conversation_id` | int64 / 十进制字符串 | `organization_direct_conversation.id`；服务端据此解析组织并校验发送者、对端与成员资格 |

- 服务端仅在受理事件载荷与出站离线/投递信封中输出这两个键（信封中 `conversation_id` 为十进制字符串，`conversation_kind` 为字符串）；空两列即个人消息。客户端凭信封顶层键区分同一对人的个人与企业单聊，不得靠正文推断。
- 受理先经成员修订栅栏与可见性起点检查；`e2ee=null` 仅当部署整体关闭 E2EE（`storage_mode=disabled`）时明文可用，否则必须从首条起携带非空 `e2ee` 信封，明文返回 `policy_violation`（`reason=encrypted_message_required`）。
- 组织成员被停用/移除后拒绝受理；投递与离线补拉按 accepted_at 与成员恢复后的 `visible_since` 过滤，不补投恢复前消息。
- 企业单聊历史与检索使用独立 JWT 路由 `GET /api/v1/organizations/:organization_id/direct-conversations/:conversation_id/messages` 与 `/search`；个人 `/msg/history`、`/msg/offline`、同步、会话列表与 `/fts/msg` 均排除企业单聊行。
