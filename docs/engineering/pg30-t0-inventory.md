# T0 消息入口与停库盘点

静态基线为 Backend 24e60cb8bb86f9c25287a4133d1d290b61aa22c1，实际声明 Journal 7c9b4c4。Flutter、Admin 或广州自有坐席端的验收版本待登记。本次仅查源码和已有收据。下表“依赖”指源代码中存在 PG 路径，缓存命中不能证明停库全程可用。“候选实证”只适用于收据绑定版本。

| 入口及 action | 停 PG 判断、证据和待补验 |
|---|---|
| C2C 空 action，已切换的普通文本 | 唯一已有长停库实证的业务路径。M10 候选 0712bf7a 持续确认 15123 条，恢复检查点 15127；超载在线 2171/13536，离线队列裁剪带来静默漏收。现候选还需确认 JSON/Protobuf 路由、提交 ACK、旧租约跨 20＋30、实际终端补齐。 |
| C2C 空 action，未切换会话、加密正文、附件、引用、阅后即焚 | 普通文本 WAL 证据不可继承。检查原 PG 写入或 Journal 消息类别拒绝；分别验证密钥和附件授权、引用、有效期。 |
| C2C message_revoke、message_edit、message_read | 独立动作处理，涉及原消息/权限或持久状态；未取到脱 PG 证据。逐项验证修改后多端一致和重试，验证乱序动作不会先于原消息。 |
| C2C message_revoke_ack、message_edit_ack | 当前内置兼容空操作。验收应确认实际动作的持久状态及客户端交互，不把空 ACK 算作效果落地。 |
| C2C message_read_ack、message_input | 前者单独核对已读回执状态，后者按短时在线提示验收。两者均缺停库端到端证据，受限 WS 模式也要逐项测。 |
| C2C journal_c2c_lease | 新签/续签依赖 PG 权威数据。已签租约可按设计依赖 Ra 校验，但基线上限 1800 秒；保留过期及撤权。 |
| C2C device_ack | 已有 Journal 写入实现。需验证停库期间实际终端发送、两种 WS 协议接入、重试、游标重启与恢复；独立于旧 CLIENT_ACK。 |
| C2C e2ee_room_key | 注册后回到 C2C 消息流；未覆盖于普通文本 WAL 验收。验证设备授权、密钥分发与恢复。 |
| C2G 空 action、e2ee_room_key | 群成员发送预检、管理员校验、扇出与持久化依赖现有群数据路径。缺停库证据。验证群成员快照、退群/封禁后的可见性以及加密密钥分发。 |
| C2G message_revoke、message_edit、message_read | 均走群操作处理。核验 PG 成员及原消息/已读游标依赖；验收群广播、用户游标与动作幂等。 |
| C2G message_revoke_ack、message_edit_ack | 独立兼容处理；核验客户端依赖及 ACK 实际语义，不能以此替代原动作效果。 |
| C2S to=sync | 依赖 msg_archive_ds:history_batch，停库需定义安全读数据来源与水位。覆盖游标断档和权限变化。 |
| C2S to=bot_*、其它 to | 现协议返回已废弃或不支持；回归既有响应。实际 Agent 对话通过 C2C/C2G 和后台回复，见下行。 |
| S2C C2C_DEL_EVERYONE、C2G_DEL_FOR_ME、C2G_DEL_EVERYONE | 分别验证删除双方、仅本人、全群。依赖原消息及群权限/写入，不具备停库实证。 |
| S2C e2ee_key_changed_ack | 独立入口，验证实际通知状态和多设备结果；不能从有同步应答推导持久处理完成。 |
| WebRTC OFFER、ANSWER、CANDIDATE、BYE | 服务端以 webrtc_* 转发，依赖好友和黑名单判定及在线进程投递。停库可用性未证实；实测双端呼叫、取消/拒接/占线/超时对应的真实帧，跨设备接听合成 BYE、重复乱序与过期禁止重放。信令 ACK 仅代表服务端接收。 |
| WS 心跳、CLIENT_ACK、CLIENT_NACK、断线重连 | 已有会话有 Journal 心跳路径，受租约及 Ra 限制。投递 ACK 按业务类型独测，重连/冷授权与首次登录需单独追 PG 权威读；不能继承热连接证据。 |
| S2C 群系统通知 | group_member_join、group_member_leave、group_transfer、group_member_alias、group_member_mute、group_member_role、group_notice_published。通知包含 PG 事务后发送和在线直推。分别核验事务状态与消息一致性、停库允许的操作、重复通知与恢复补拉。 |
| S2C 账号与密钥通知 | logged_another_device、user_cancel、e2ee_device_key_changed、e2ee_trust_changed。验证真实撤权与通知均可观察，安全控制不能只靠在线提示。QR 登录事件经 qr_login_event_ds，单独测授权 PG 依赖和终态。 |
| S2C 消息和会话通知 | message_reaction、message_pinned，以及 conversation_logic/conversation_pin_logic 动态生成的事件。在线直推要验证受限连接能接收，持久状态依赖所属写入及重连同步。 |
| S2C 频道通知 | channel_updated、channel_deleted、channel_subscribed、channel_unsubscribed、channel_unread_count、channel_message、channel_message_deleted、channel_message_revoked、channel_message_edited、channel_invitation_created、channel_order_paid、channel_admin_added、channel_admin_removed、channel_admin_role_updated。逐项核验源事务、保存策略和补回。没有停库证据。 |
| 后台 Agent 和动态通知 | agent_task_observer 的 working/submitted/progress 与 llm_stream 的 stream_delta 为在线短时输出；ai_agent_reply 和 ai_agent_group_reply 的最终回复单独核对持久结果。moment_logic_notify 还有动态 Action。重启及受限 WS 投递未验。 |

代码入口为 src/lib/imboy_ws_action_registry.erl、src/logic/message_router_logic.erl、src/api/websocket_handler.erl（235–251、799–820）、src/logic/msg_c2s_logic.erl、src/logic/msg_s2c_logic.erl、src/logic/webrtc_ws_logic.erl。后台从 msg_s2c_ds:send/send_tx、message_ds:send_next、imboy_syn:publish 反查生产者。当前清单覆盖静态内置 WS 注册项及识别到的后台家族。T7–T9 要在具体候选继续枚举动态 Action、HTTP 和定时/异步入口，核对运行时插件注册与实际坐席客户端发出的事件，补齐逐项证据。未枚举部分保持待核验。

证据复用以仓内 receipts/m09-drill-receipt-v2.json、m10-1800s-drill-receipt.json（均在 docs/engineering）及接力计划列出的过期和漏收审计为准。Journal 兼容状态回填在 2849a6b。当前初步估计单人全范围 15–30 个工作日，以已有客户端可兼容、单独 PG 故障及既有基础设施可用为前提。C2C/租约/漏收约 3–6 日，群域 4–7 日，C2S/S2C/后台 4–8 日，RTC 2–4 日，跨端验收和 WAL-only 清理 2–5 日。群成员和冷授权若需独立权威状态，先定设计再估时。首个 48 小时集中于固定终端、重现漏收、租约修复与定向回归、清理清单，短回归到位才启动一次 C2C 20＋30，整体验收放在全动作候选完成后。

## T7 首个缺口的源码定位

- 普通群消息从 `msg_c2g_logic` 进入 `group_member_logic:send_precheck/2`，随后经 `msg_store_ds:stage` 到 `msg_store_repo` 的接受事务。成员和禁言预检失败可能折叠为 `not_member`；必须区分权威不可用和已确认无权限。PG 接受事务还分配会话序号、物化群消息、决定接收者。单独绕过预检无法获得停库可用性。
- 群撤回和编辑复用 `stage_and_deliver_group_action`，动作依赖原消息和成员集合，提交后才按成员扇出。现有 Journal 证明覆盖用户、设备、会话与双向关系，没有群成员和成员代际键。直接复用单聊 lease 不能表达禁言、退群、管理员动作或历史可见性。
- 首个实现切片是已有群会话普通文本。先确定群所有权、群成员代际及禁言/撤权的权威来源，再让同一个有序写入决定授权、幂等和序号。对照现有 PG 接受事务确认收件人及历史可见性，复用既有群消息投递与同步协议。未切换群仍按现有 PG 写链路。受限会话仅允许已有且可验证的权限，不能因 PG 查询失败被误判为已退群。
- 首轮验收使用两名成员和一名已退群用户，验证停库前签发、同 ID 重试、提交与扇出、停库期间撤权拒绝、恢复后序号与投影、离线补回；再分别接入加密正文、引用、阅后即焚和注册动作。此节基于源码，群聊尚无停库运行证据。

### 群聊切换合同

当前 PG 顺序由 `msg_store_repo` 的群锁、`allocate_c2g_seq/2` 和同事务的 `authorized_c2g_recipients/4` 固定。事务同时提交请求身份、收件人快照、staging、物化和业务副作用。现有动作 SQL 使用原消息不可变收件人快照，再按读者当前入群世代求交集。普通新消息和历史动作因此需要不同的授权输入。

| 交界 | 必须实现的约束 | 可执行验收 |
|---|---|---|
| PG → Journal 所有权 | 采用独立 C2G 切换记录。先在原群锁下关闭 PG 接受并记录已提交群高水位，再在 Ra 激活新 epoch。状态未知时拒绝提交。切换完成后，旧 PG 写入入口及重试入口都必须受同一 fence 保护。 | 在 PG 侧闭合后、Ra 激活前杀进程；重启仍只允许零个或一个写入权威。并发的 PG 发送与切换不能产生重复序号。 |
| 成员权威 | Ra 群状态保存成员世代、角色、可见起点、禁言及群策略版本。角色调整、退群和封禁须经过同一有序状态；若控制面只把撤权异步发往 Ra，PG 提交和 Ra 生效间会留下越权窗口。未知版本拒绝。 | 保持老会话连接，先提交退群/禁言，再送旧凭证与旧消息重试。新发送必须拒绝，重入群也无法读取上一世代有权范围之外的消息。 |
| 普通 C2G 提交 | 在单个有序命令内检查群 epoch、会话撤权及发送者成员世代；分配群序号并固化受限大小的收件人集合。相同身份与内容重试返回原序号及提交结果，不重复 fanout；相同 ID 内容不一致应返回冲突。 | 双发送方并行、重复和冲突三组；比较提交、实时投递、离线补拉和 PG 投影的 ID/序号，覆盖接收者退群与 ACK 之间的交错。 |
| 投影与回读 | 复用既有群正式消息和收件人快照模型。投影使用事件携带的序号及提交时快照，恢复时不得按当前成员重新计算。PG 检查点与物化须同事务；重放不能重复触发推送、Agent、附件或撤回副作用。 | PG 恢复期间持续接受新消息；在 PG 已提交而 Journal checkpoint 未推进时中断 projector，再核对快照、消息和业务副作用。 |
| 群动作 | 撤回/编辑应同时检查提交时原收件人和当前授权世代，保留原消息不可变身份与动作顺序。引用、附件、E2EE 和自毁到期也需要各自的权威数据，不能从普通文本切片继承通过结论。 | 给退群后重加入者重放旧操作；验证该设备不可见越界历史，原授权设备按序应用，重复动作不产生副作用。 |

实现顺序先固定「切换写入 fence＋群状态顺序」，再接普通文本 append 与投影。任何先接 WAL 但绕过原授权或允许双写的中间候选均不具备停库验收资格。
