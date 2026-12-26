# AC-082 验收裁决 / Acceptance verdict

**PARTIAL：群级强制 E2EE 的 C2G 两组通过，AC-082 整体不签 COMPLETE。** /
Group-required C2G passed both transports; full AC-082 is not complete.

- Backend `d875dcc3207e6565f03badc709eccdaf1f2372eb` / tree `79ed7a17848c596e68576e3d58013fe969c824de`；Journal `9854dbab52bc8d6adfb9e334f47f24286cdbfee5`；test-only `31ca68c22c95e09934684ed50b3f2438b2944c75`。只在本机独占资源验证，无生产连接。 / An isolated local run only.
- **C2G + HTTP / gRPC：PASS，2/2。** 全局 optional 且群模式为 1，真实授权 WebSocket 收发、原 `msg_id` 的 `C2G_SERVER_ACK`、Journal 读回、收件设备 `CLIENT_ACK_CONFIRM` 及 Journal ACK 事件均可追踪；投影屏障后消息摘要相同，异步检测、审核和 staging fallback 无观测增量。隔离检测端接收到合规资料字段正例；只证明 Backend 的 HTTP/gRPC 接线与排除，不是扫描引擎、App UI 或设备密钥分发验收。
- **全局强制 E2EE 的 C2G：实测 FAIL（独立诊断）。** 真实 WebSocket 返回 `policy_violation`，未发 SERVER_ACK；不把群级结果外推到全局配置。 / A separate global-required run was refused.
- **普通 C2C + HTTP / gRPC：FAIL，2/2。** 两次独立的明文对照均写入 WAL、到达对端并收到设备 ACK；实际生成的 Olm.V1 加密消息在入站返回 `service_unavailable`，没有 SERVER_ACK、Journal 事件或对端投递。加密策略未绕过，零检测不能算投递后排除。企业直聊不是替代品。 / Both ordinary C2C Olm.V1 cases failed before append; their identical plaintext controls worked. This does not cover PFv3.
- **发版裁决 / Release verdict：** 不放行 E2EE + TextGuard 联合投产；E2EE disabled 一期仍按它自己所有 RC 门禁裁决，不能依据本次补验直接发布。主线、远程、生产数据和 Schema 未改动。 / Do not ship the combined scope on this evidence. The E2EE-disabled release has separate unchanged gates.

测试命令、逐组条件和原始证据见 [TEST_COMMANDS](TEST_COMMANDS.md) 与 [TEST_MATRIX](TEST_MATRIX.tsv)；归档在 RC 任务包 `run/ac082-20261223/`。

## 定向回归 / Targeted regression

真实固定版本 TextGuard 的 business 213/213、shadow 61/61、integration 119/119，合计 393 个内层用例；EUnit 外层 31/31（含 3 个包装器和其余 28 个相关用例，不与内层重复累计）。既有 AC-082 注册用例 16/16，含 4 条无 Journal fail-closed 和其他 12 条；不替代四组线上路径定向实测。定向命令 exit 0；含构建 404.09 秒。 / All targeted suites passed in the isolated fixture; these are not a full EUnit result and do not turn the live C2C failures green.
