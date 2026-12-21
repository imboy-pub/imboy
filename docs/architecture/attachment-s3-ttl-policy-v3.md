# ADR: V3-TTL-POLICY — Attachment S3 Signed-URL 授权窗口与撤权合同

> TASK_ID=S3S-20261130-V3（RUN imboy-two-parallel-20261130-v3）
> 状态: FROZEN（V3 计划 §1.2/§1.3 冻结执行决策；依据 4 份 W0 审计实证回填现值）
> 关联: `attachment-direct-transfer-v1-protocol.md`、`attachment-s3-only-v3-contract.md`、`s3-direct-transfer-plan-v2.3.md`
> 冻结合同权威测试: `test/logic/attachment_v3_download_contract_tests.erl`

## 1. 决策

V3 接受有界 S3 presigned URL bearer-capability 授权窗口，并以此为基础退役 download Edge。
不再宣称每个 Range 请求即时重授权。Backend 每次**签发/续签** URL 必须重验当前 ACL；
已签发 URL 的最大剩余可用窗口 = 该场景 TTL。

## 2. 冻结 TTL 矩阵（上限，不得延长）

| Scope | S3 URL TTL 上限 | 客户端要求 |
|---|---:|---|
| ordinary_private / web | 120s | URL 缓存 ≤90s；账号切换清缓存 |
| group/channel/moment restricted | 120s | 每次 mint/renew 重验 ACL |
| eb/seat/visitor/widget | 60s | S3 fetch `credentials: omit`；不发 JWT/Cookie/visit token |
| talk_record playback/parts | 120s | 到期前续签；Range 失败按当前播放位置恢复 |
| talk_record export | min(60s, export remaining TTL) | 不持久化 signed URL；失败重新授权 |
| ai_provider source / client-audio | ≤300s 且 ≤source lease | provider submit 前签发；失败不复用过期 URL |
| avatar_unpublished preview | 60s | alias/actor 每次 mint 重验（admin `avatar_direct op=preview`） |
| avatar_published/public assets | public URL | 不承诺撤回已缓存公开字节 |

env 覆盖只允许向下钳制（如 playback 钳 30..120s、export 钳 30..60s），不得超过表内上限。

### 头像发布与预览

只有已确认的 application 头像会话可显式发布。服务端校验主体、扫描结果和最终上传版本后，从私有桶复制到独立的公开桶。公开 URL 基址必须指向该公开桶。预览不触发复制。旧别名缺少公开复制回执时，预览仍走私有签名，显式发布才补齐复制。

复制前持久化派发令牌。明确未派发时允许重试，超时或结果不明时保留来源并停止自动重发，需核对公开对象及发布记录。复制完成后在同一事务确认回执并登记别名。公开对象可能先于事务确认可读。撤销别名或预览窗过期不会删除公开副本，也不会撤回缓存。

## 3. 撤权语义（边界，不伪称即时撤权）

1. ACL revoke → 立即阻止新 mint/renew（每次 mint/renew 强制重验）。
2. 已签发 URL 在剩余 TTL 内仍可被持有者使用（bearer capability）。
3. 最坏新增暴露窗口 ≤ 对应场景 TTL；已下载字节/浏览器缓存/播放器缓冲/在途请求不可远程收回。
4. 私有数据绝不转 public bucket 绕过授权。
5. 业务若必须即时撤销未过期 URL——该能力与纯 presigned URL 不兼容，V3 明确不伪称实现。

## 4. 票据与缓存合同

- Backend 授权票据 TTL 与 S3 URL TTL 分开计算；可重复兑换的旧 ticket 每次兑换=一次 mint，重验 ACL。
- 受控响应 `Cache-Control: private, no-store`；下载载荷信封 `{url, expires_at(unix 秒), method}`。
- 客户端内部 URL cache ≤ 对应 TTL（普通 ≤90s）；`expires_at` 先到先失效。
- signed URL 不写入 journal/localStorage/普通日志/access log。
- 播放器/provider 不适配：续签、Range resume、分段拉取；只在表内上限内调整；仍不能通过 → `BLOCKED_TECHNICAL`。

## 5. S3 endpoint / CORS 合同

三类配置不混用：内部 `IMBOY_GARAGE_ENDPOINT`（`http://garage:3900`，绝不外泄）/ 客户端签名 API
`IMBOY_GARAGE_PUBLIC_ENDPOINT`（回落 endpoint）/ 公开 Website base URL（仅 public bucket）。

CORS：methods `GET, HEAD, PUT, OPTIONS`；Allow-Headers `content-type, x-amz-checksum-sha256`；
Expose-Headers `ETag, Content-Range, Accept-Ranges, Content-Length`；Origin 一方白名单回显，
未允许 Origin 不回 ACAO；hide 上游 CORS 头防双 ACAO；access log 不落签名 query；
**preflight 只能在 nginx 终结（GAP-2：裸 Garage 拒绝 OPTIONS）**；Nginx 仅透明 ingress
（`proxy_request_buffering off`、`proxy_buffering off`）。

## 6. Garage 实证修正（B02 实桶探针，2026-11-30）

- **GAP-1**：Garage 过期 presigned URL 返回 `400 "Date is too old"`（非 AWS 式 403）。
  下载 GET 的可恢复 4xx（如 400/403/410）视为签名 URL 失效：客户端重新 mint 并最多重试一次；**404 表示对象不存在/已删除，不重签**。5xx 与网络错误直接冒泡，不自动重试。上传 PUT 的 4xx 按上传会话/校验错误处理，不套用下载 GET 的重签规则。
  重 mint 后仍失败才冒泡为业务错误；404=对象已删（终态不重签）。
- checksum：PUT 带 `x-amz-checksum-sha256`（Base64 raw SHA-256）正确回显，坏值 400 InvalidDigest。
- Range 206/416 正常；匿名 GET/PUT 全 403。

## 7. Garage 唯一 provider

Garage 是当前唯一正式 S3 provider；COS/OSS 未逐 provider 验证不得宣称兼容（T58）。

## 8. 现值→目标 变更记录（B1 W0 审计 + 实施波）

| 域 | 旧值（位置） | 新值 |
|---|---|---|
| 普通私有 GET | 600s（attach_logic.erl:35 + attachment_download_ticket.erl:6） | 120s |
| Web 域派生 key | 600s（逐请求重验） | 120s 直签 |
| EB/Seat/Visitor | 300s 票据（eb_asset_download_ticket.erl:16）+ 600s 边缘 presign（eb_asset_store.erl:269） | 60s 直签 |
| Avatar 未发布预览 | 300s（attachment_ds.erl:395-400）+ /_avatar 边缘别名 | 60s 直签（op=preview）；published=public URL |
| Talk playback | 票据 300s env + 边缘 600s（playback_stream.erl:85,119） | 120s（env 钳 30..120） |
| Talk parts | 300s（parts:135） | 120s + proof receipt mint 门 |
| Talk export | 600s（export_download:131） | min(60s, remaining)（env 钳 30..60） |
| Talk client-audio | 600s（client_audio_ds:32） | ≤300s ≤source lease |
| dv1 grant PUT | 3600s（attach_direct_logic.erl:42） | 不变（上传 grant，7200s deadline 约束）；新增 abort/confirm 动作 |
| multipart 入口 | `/api/v1/attachment/upload` BEAM 流式可达 | 410 `multipart_upload_retired`；presign `method=multipart` 拒 |
| EB confirm | BEAM 全量字节校验（≤25MiB stream_content） | HEAD port + winner proof receipt，无 proof fail-closed `object_proof_required` |

## 9. Edge 退役前置（W6 gate，B13 执行）

1. 所有客户端读取入口已支持 S3 direct GET（Flutter ade8f5e46 / Admin 41e60a995 已完成）。
2. 所有 scope TTL/revoke 按 §2/§3 落地并有自动化测试（contract test 10/10）。
3. URL expiry/cache/Range/HEAD/206/416/304/401/403/404、账号切换、CORS 测试通过（B02+B2/B3 套件；live vhost 冒烟待宿主 reload）。
4. Talk-record legacy parts 有可信 SHA-256 proof receipt，否则 fail-closed（00000295 + talk_record_part_proof.escript）。
5. 旧客户端最低版本与停签发策略明确（multipart 410 升级错误；presign multipart 拒）。

## 10. 不变式重申

- 预算不变：≤3 写 attempts/session（PG 23514→409）、≥4 并发 session 拒、7200s 总 deadline、100MiB/25MiB 上限。
- `UNKNOWN_QUARANTINED` 不得凭 HEAD 可见或 hash 巧合晋升。
- SQL 锁事务内无网络 I/O；winner/GC 锁序不变。
- FINALIZING 附件不可随消息发送。
