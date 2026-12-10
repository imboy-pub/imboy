# OA 登录通知提前已读根因与验收

审计基线为 Backend `c83365b275d35dfc14d1b40a089fe1e7fa1d1946`、Flutter `eb8e0701cd948eb6ac64b6c97aa9a005ae5dc6c6` 和 Admin `2a2da5d26b5be9b51297441ff29e68c3ed1e9d3d`。

## 根因与复现

`enterprise_directory_pending_link_logic:notify_linked/4` 在目录身份关联事务中调用 `enterprise_user_notice_logic:notify_linked_tx/3`。`enterprise_directory_source_repo` 的存量管理员授予及审批分支也通过 `enterprise_user_notice_repo` 写入同一通知表。

登录时 `src/api/passport_handler.erl:508` 调用 `user_logic:attach_enterprise_notices/2`。`enterprise_user_notice_logic:attach/2` 启动短事务，主线的 `enterprise_user_notice_repo:take_unseen_tx/3` 在返回查询结果前调用 `mark_seen/2` 写入 `seen_at`。事务在登录响应发送前提交。Flutter 的 `lib/page/passport/enterprise_notice_payload.dart:7` 随后把响应写入内存 `_pending`，`lib/page/passport/login_page.dart:374` 取出并清空队列，再调度弹窗。

一次性 PostgreSQL 复现运行主线仓储模块，插入合成通知后连续调用两次 `take_unseen_tx/3`。第一次取数已提交 `seen_at`，第二次返回空列表。整个过程发生在客户端参与之前。`baseline-pg.log` 最后一行记录复现结论，前序保留首次连接配置错误。

## 调用链与修复

- Flutter `websocket_message_parser.dart` 的 `parseWebSocketMessage` 解析消息。`message_s2c.dart` 的 `switchS2C` 合并同 ID 在途处理，`_processS2C` 完成后由 `_sendS2CAck` 确认投递。`_handlePullOfflineMsg` 恢复离线消息，`_handleMessageReadSync` 处理消息已读同步。`message_persistence.dart` 的 `_processMessageInBackground` 以本地事务结果决定普通消息是否可以确认投递。
- Flutter `notification_provider.dart` 的 `notificationService` 提供 `NotificationService`。`notification.dart` 的 `showMessageNotification` 走系统通知，`_handleNotificationResponse` 和 `_handleNavigation` 负责点击与路由。OA 登录通知使用应用内弹窗。
- Backend 通用消息通过 `msg_store_ds:stage` 建立持久 staging，S2C 由 `msg_s2c_ds:write_msg` 落盘并由 `read_offline_page/4` 按设备补拉。`msg_ack_logic:client_ack/4` 分发 S2C 确认至 `msg_operation_ds:ack_s2c_msg/3`，批量确认走 `ack_s2c_batch/3`。这些确认记录投递完成并据此停止设备重试。OA 登录通知使用独立的 `enterprise_user_notice.seen_at`。
- 登录响应保留 `enterprise_notices`，查询没有写入。Flutter `EnterpriseNoticeHost` 认证后拉取，`EnterpriseNoticeInbox.deliver` 先提交账号级 SQLite v43 事务，再调度弹窗。用户点击「确定」或「企业空间」时保存本地确认。`_flush` 同步待确认 ID，POST 按认证账号及 ID 更新 `seen_at IS NULL`。展示失败或本地写入失败留下待展示记录，响应丢失时可重试确认。
- 两个设备各自保存已拉取的通知。用户明确确认后服务端记录账号级已读，已落盘的其他设备仍可展示自己的待处理副本。账号切换取消请求并检查会话代次。通知 ID 使用十进制字符串，确认时删除本地正文，保留 ID 去重。

## 复现矩阵

| 场景 | 本地证据及待验收项 |
| --- | --- |
| 到达后立即杀进程 | 主线 PG 复现证明原丢失窗口。候选 SQLite 关闭重开测试通过，真机强杀待测。 |
| 已持久化但尚未展示 | SQLite 重开保持待展示，PG 重读仍返回未确认记录。 |
| 展示失败或抛异常 | Inbox 展示异常及 Widget 路由移除时，确认次数均为零。 |
| 展示期间断网 | 夹具模拟展示后确认请求失败，SQLite 保留待同步记录，真机断网待测。 |
| 同一通知重复投递 | SQLite 按主键与确认状态去重。 |
| App 重启恢复 | SQLite 重开恢复待展示及待同步记录，系统级重启待测。 |
| 多设备同时在线 | 双 PG 连接独立读取同一通知，双 SQLite 模拟设备各自保留副本，双真机待测。 |
| 账号切换时迟到 | Inbox 会话代次守卫拦截迟到写入，真机切换待测。 |
| WebSocket 重连和离线补拉 | 通用消息回归与 OA 待确认重试测试通过，真实重连触发和补拉待测。 |
| 已展示后再次投递 | 用户已确认则不会再次弹出，POST 重试保留首次 `seen_at`。展示后尚未点击即中断时会重新展示。 |

## 验证与兼容性

本地执行记录保存在任务目录 `.task-state/oa-notice.YyWqBH/`。

- `backend-delivery-final.log` 记录 23 项定向 EUnit，含双连接 PostgreSQL、路由与 Native/Web 回环 Cowboy。双连接使用无 `DELETE` 权限的 `v5_app_runtime`，独立夹具连接负责清理。Cowboy 用例使用认证和 Logic 替身。`backend-pg-ack-final.log` 记录 34 项通用 ACK 回归。
- `backend-delivery-gates.log` 记录编译、格式、REST、安全、模块边界、纵切架构及迁移检查。`user_handler` 到 OA 专用 Logic 的依赖加入单模块边界清单。
- `flutter-final-focused-v2.log` 记录 120 项定向测试，`flutter-final-chrome-v2.log` 记录 2 项 Chrome SQLite 测试，`flutter-final-analyze.log` 记录全仓静态分析。`flutter-pr-macos-v2/summary.json` 记录 macOS PR 范围 1,457 个执行实例、16,330 项通过、零失败、零跳过。原始收据绑定提交前的候选，`flutter-commit.log` 记录提交树对应关系。

发布时应先升级全部服务端实例，再切换 Flutter。旧服务端仍会在登录响应前消费通知。旧客户端连接已升级的 Backend 时，可能在多次登录中重复弹出未确认通知。历史 `seen_at` 缺少客户端阅读凭据，无法准确批量恢复。候选已移除登录取数即已读的写入路径。真实 OA SSO、真机及外部推送待验收，发布环境的端到端结论以实际部署和真机证据为准。
