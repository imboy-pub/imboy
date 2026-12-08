# RTC 真机媒体验证正式卡 / RTC Device Media Verification Card

> 车道 / Lane: PG30 residual · agent-4（rtc-probe）
> 状态 / Status: **OPEN — 待属主执行 / OPEN — owner to execute**（信令级已软件闭环，媒体面无法本机替代）
> 信令级证据 / Signaling-level evidence: [receipts/rtc-dual-session-probe-receipt.json](./receipts/rtc-dual-session-probe-receipt.json)（ALL PASS，2026-12-08）

---

## 0. 为什么需要这张卡 / Why this card exists

WS 信令面（`/api/v1/ws` 的 `webrtc_offer/answer/candidate/bye` 经 `rtc:` Journal 分区 append/commit/readback、PG 停库续传）已在单节点双会话探针中**逐帧闭环**（见回执）。但信令 ACK ≠ 媒体连通：
`webrtc_call_state` 只约束信令状态机；真实媒体（SFU 发布/订阅、ICE relay、音视频轨）只能由**两台真机**取证。
按 `docs/plans/2026-09-21-livekit-single-service-zcode-orchestrate-v1.md` 的 LK-TEST-01 与 BLOCKED_DEVICE 纪律：
**模拟器 / mock / 单机 UI 测试不得计为媒体 PASS**。

The WS signaling face (offer/answer/candidate/bye over `/api/v1/ws` with `rtc:` partition append/commit/readback and PG-outage continuation) is closed frame-by-frame by the dual-session software probe (see receipt). But a signaling ACK is not media connectivity: `webrtc_call_state` only gates the signaling state machine. Real media (SFU publish/subscribe, ICE relay, audio/video tracks) can only be evidenced on **two real devices**. Per LK-TEST-01 and the BLOCKED_DEVICE rule in `docs/plans/2026-09-21-livekit-single-service-zcode-orchestrate-v1.md`: emulators / mocks / single-device UI runs must NOT count as a media PASS.

---

## 1. 前置 / Prerequisites

| # | 项 / Item | 说明 / Notes |
|---|---|---|
| P1 | 小米真机 ×2 / 2 Xiaomi devices | 登录两个互为好友的 fixture 账号；一台 Wi-Fi、一台蜂窝（relay 取证需要非对称网络）。Both logged-in friendly fixtures; one on Wi-Fi, one on cellular (asymmetric network forces relay evidence). |
| P2 | LiveKit 服务器 / LiveKit SFU | 按 `docs/plans/2026-09-21-livekit-single-service-*-v1.md` 部署；容器 running + HTTP 200 **不等于** PASS。Deployed per the LiveKit plans; container up + HTTP 200 is NOT a PASS by itself. |
| P3 | TURN / embedded TURN | 真实 relay candidate 必须出现（`relay permission>0`）；没有 TURN 的 host-only 打通不算 PASS。A real relay candidate (permission>0) is required; a host-only connection is not a PASS. |
| P4 | `{journal_rtc_enabled,true}` 环境后端 | 启动链见回执 `environment.journal_env_keys`（含 `journal_lease_tenant={dedicated,...}` 与 PG `features` 行 `{"rtc":true}`）。Boot chain in the receipt's `environment.journal_env_keys` (incl. dedicated tenant + PG `features` row `{"rtc":true}`). |
| P5 | 媒体面审计口 | `iPrint('> rtc ...')` 日志 + LiveKit 服务端参与者/轨事件。Client `iPrint('> rtc ...')` logs + server-side participant/track events. |

设备被占用时按编排计划登记 `BLOCKED_DEVICE`，**不得**用模拟器替代。Register `BLOCKED_DEVICE` if devices are unavailable — never substitute emulators.

---

## 2. 步骤 / Steps

以下每步都走**真实客户端 + 真实 WS 路径**（imboyapp `lib/service/websocket.dart` → `/api/v1/ws`，非合成注入）。
Every step uses the real client over the real WS path (imboyapp `lib/service/websocket.dart` → `/api/v1/ws`), no synthetic injection.

### S1 呼叫建立 / Call setup
1. A（主叫，视频通话）发起 → 客户端发 `{"type":"webrtc_offer","id":"<callId>","to":"<B>","ts":<now>,"payload":{"sdp":...}}`（帧契约 = `webrtc_signal:normalize/4`：`id/type/from/to/ts/payload`，`ts` ∈ [now−30s, now+5s]）。
   A starts a video call; the frame contract is `webrtc_signal:normalize/4` (id/type/from/to/ts/payload, ts within ±window).
2. B 响铃页出现 → B 回 `webrtc_answer`。双端观察会话状态一致（ ringing → active ）。
   B answers; both sides observe consistent ringing → active.
3. 每帧核对：发送端收到 `WEBRTC_SERVER_ACK`；接收端收到 `WEBRTC_*` 交付帧；服务端日志出现对应 `rtc:` 分区 seq。信令 ACK 仅代表服务端接收（T0 盘点口径）。
   Each frame: sender gets `WEBRTC_SERVER_ACK`; receiver gets the `WEBRTC_*` delivery; server log shows the `rtc:` partition seq. ACK means server-accepted only.

### S2 媒体面 / Media face（LK-TEST-01）
4. 双端 LiveKit Room connect 成功；**麦克风总是尝试发布**；视频通话时相机发布（imboyapp `p2p_call_screen_provider.dart`：`setMicrophoneEnabled(true)` → 视频时 `setCameraEnabled(true)`）。
   Both rooms connect; mic always attempted; camera for video calls.
5. 取证 / Evidence: 双端均出现**真实 relay candidate**、远端音/视频轨到达、可听可见；服务端 LiveKit 侧 track publish/subscribe 事件。
   Real relay candidate on both ends, remote audio/video tracks arriving, audible/visible; server-side track publish/subscribe events.

### S3 MEDIA 前置权限四子路径 / MEDIA pre-permission four sub-paths
（客户端 / client: `lib/component/webrtc/media_permission.dart` + `p2p_call_screen_provider.dart`）
- **MP1 响铃期相机预览**：`_doStartLocalPreview` 失败 → 错误横幅 + `permissionTarget=camera`，通话不死。
  Ringing-phase camera preview failure → banner + `permissionTarget=camera`, call survives.
- **MP2 接通时麦克风**：`setMicrophoneEnabled` 失败 → 横幅 + `permissionTarget=microphone`，不判死通话。
  Mic enable failure on connect → banner + `permissionTarget=microphone`.
- **MP3 接通时相机（视频通话）**：`setCameraEnabled` 失败 → 横幅 + `permissionTarget=camera`。
  Camera enable failure on connect → banner + `permissionTarget=camera`.
- **MP4 恢复路径**：设置页授权后回前台 `onAppResumed` → **以真实查询结果为准**（MEDIA-02/03："打开过设置"≠已授权，`isMediaPermissionGranted`）→ 重建轨成功才清横幅。
  Recovery after granting in Settings: `onAppResumed` re-queries the REAL permission state (opened-Settings ≠ granted) and clears the banner only after the track is rebuilt.

### S4 bye 派发窗口 / bye dispatch window
（客户端 / client: `lib/service/message_webrtc.dart` `handleWebRTC`）
6. 通话页 overlay 已插入但信令订阅未就绪的窗口内到达的 `answer/bye` **必须入队回放**（`queuePendingWebRTCSignal`），不得丢失；`WEBRTC_BYE/BUSY` 按 msgId 判定归属，只收敛当前通话，迟到旧通话信令不污染新通话（CALL-11 / UX_SPEC §8）。
   answer/bye arriving while the call page exists but its subscription is not ready MUST be queued and replayed (`queuePendingWebRTCSignal`); BYE/BUSY converge by msgId only for the active call; late signals of stale calls must not pollute a new call.

### S5 多设备与终止 / Multi-device & termination
7. 跨设备接听合成 BYE：A 的 answer 到达后，B 同账号其他设备收到 `from=主叫` 的 `WEBRTC_BYE(reason=answered_elsewhere)`（服务端 D2=B 先接先赢，`webrtc_ws_logic:notify_answered_elsewhere/3`）→ 来电页关闭、停止响铃。
   Answered-elsewhere: other devices of the callee receive the synthetic `WEBRTC_BYE(reason=answered_elsewhere)` and close the incoming-call screen.
8. 双端 bye 双向终结（本探针已覆盖 journal 面：bye → phase=ended，对端收到 `WEBRTC_BYE`）。
   Two-way bye termination (already covered on the journal face by the probe: bye → phase=ended).

### S6 异常信令 / Adverse signaling（T9 要求 / T9 requirements）
9. 乱序/重复/断线/超期信令不得造成重复响铃、幽灵通话：重发同 digest = `duplicate`（同 seq，零新账）；`ts` 超窗 = stale 拒绝；bye 后再发任何信令 = `invalid_transition`/`denied`。
   Out-of-order/duplicate/disconnect/expired signaling must not cause double ringing or ghost calls: exact resend = duplicate (same seq), stale ts rejected, post-bye signals denied by the state machine.

---

## 3. 裁线判据 / Cut criteria

**只有同时满足以下全部条件，才允许把 `{journal_rtc_enabled,true}` 从候选裁入开线（生产默认开启）：**

**The `{journal_rtc_enabled,true}` flag may be cut into the open line (production default on) only when ALL of the following hold:**

1. 双真机真实媒体 PASS：S2 全绿——双端真实 relay candidate + 远端轨到达 + 音视频可听可见（LK-TEST-01 全项）。
   Dual-device real-media PASS: S2 fully green — real relay candidates both ends, remote tracks arriving, audible/visible.
2. S1/S3/S4/S5/S6 无未决 FAIL：信令 ACK/交付、MEDIA 四子路径降级与恢复、bye 窗口回放、answered-elsewhere、异常信令全部符合。
   S1/S3/S4/S5/S6 with no open FAILs: ACK/delivery, MEDIA sub-path degradation & recovery, bye-window replay, answered-elsewhere, adverse signaling.
3. 信令级基线 = 本车道回执（`rtc-dual-session-probe-receipt.json`，含 PG 停库腿）保持 ALL PASS 不回归。
   The signaling-level baseline (this lane's receipt, incl. the PG-down leg) stays ALL PASS without regression.
4. 证据落 `docs/engineering/receipts/`（新回执引用本卡与 LiveKit 编排计划），失败样本逐帧可复盘。
   Evidence filed under `docs/engineering/receipts/` (new receipt referencing this card and the LiveKit plans); failures replayable frame-by-frame.

任一项不满足 → 维持 `{journal_rtc_enabled,true}` 仅在显式注入该 env 的部署开启（现行为，`config/sys.config.example` 默认 false），并在此卡登记 BLOCKED 原因。
If any criterion fails → keep the flag opt-in-only via explicit env injection (current behavior, default false in `config/sys.config.example`) and log the BLOCKED reason on this card.

---

## 4. 残余归属 / Residual ownership

- 卡片属主 / Card owner: 产品/客户端属主（真机 + LiveKit 环境唯一持有方）。
- 本车道已交付 / Delivered by this lane: 信令级双会话探针回执 + 本正式卡；PG30 T9「ws 双端」残余在**软件可证伪面**清零。
- 未替属主决策 / Not decided here: 开线时间点；由第 3 节判据机械裁决。
