# AC-082 证据复用审计 / Evidence reuse

基线 / Baseline: Backend `d875dcc3207e6565f03badc709eccdaf1f2372eb`, tree `79ed7a17848c596e68576e3d58013fe969c824de`. [PR #312](https://github.com/imboy-pub/imboy/pull/312) 的合并提交 `0ead46d6a66b189a5fb233123b7ef6eeb93f4be4` 在该基线历史内。

| 资产 / Asset | 可复用事实 / Reusable fact | 不能证明 / Not proven |
|---|---|---|
| `test/support/textguard_business_cases.erl` `manifest/0`；`test/lib/textguard_business_tests.erl` `run/3` 的 `private_e2ee` 分支 | 枚举 HTTP/gRPC × C2C/C2G；检查无 Journal 时的 fail-closed 路由和零调用。 / Enumerates both transports and keeps the fail-closed negative. | 路由在投递前就拒绝，该结果不能证明真实加密消息投递时排除检测。 / Not evidence after actual delivery. |
| 历史 `IMBOY_FULL_HTTP_API_ACCEPTANCE/run/recovery-b4cf72d8f/gates-cbd404945/full{3,4}/wscheck.py` 的 `check()`，同目录 `check.exit` / `check.log` | Backend `cbd4049452d2533b3259a5e17391b59fb48421a4`、Journal `9854dbab52bc8d6adfb9e334f47f24286cdbfee5`；双 WebSocket、真实 Megolm C2G、发送端 ACK、收件方密文/摘要。 / Historical C2G fixture with two real connections. | 不等于当前候选；无设备 ACK 或 TextGuard 传输观测；SQL 仅连查 msg_c2g、msg_store 和投影 checkpoint，不读取 staging，不能证明没有 fallback。 / Not current-candidate proof, nor device ACK, monitoring, or no-fallback proof. |
| App `integration_test/e2ee_release/harness/registered_backend_transport.dart` | 可参考注册后的发送、接收与设备 ACK 接线。 / Reusable registered-device transport plumbing. | 源码与合成 smoke 不等于该候选真实收发。 / Source and synthetic smoke are not real delivery evidence. |

## C2C 与补投 / C2C and delayed delivery

更早的 `src/logic/msg_c2c_logic.erl`（268–376 行）要求普通 C2C 的 `journal_text_context` 中 `E2EE =:= null`，不支持的信封在 append 之前被拒。当前源代码 `src/msg_journal_c2c_delivery.erl` 的加密分支绑定 `organization_direct`；普通个人 C2C 的 `build_personal_envelope/4` 走要求 `e2ee=null` 的 `eligible_body/4`。这是需真实定向测试验证的代码路径发现，不是一次实测 FAIL。不能拿企业直聊代替普通 C2C。 / The encrypted organization-direct branch is not a substitute for personal C2C; the eligibility observation is static, not a runtime failure.

`src/msg_journal_backlog_delivery.erl` 的 E2EE TODO 对应延迟排水后的补偿投递，仍调用同一投递模块。补投不等于本轮正常在线路径，不改生产实现，也不宣称恢复场景得到验收。 / Backlog compensation is separate from the immediate online acceptance scope.

历史两轮调用链 / Historical invocation: `runner.zsh` → `launch.zsh` → `replay.py:473–474` → `wscheck.check()`；4/4 脚本与原始回执哈希相符，但不重用历史端口或凭据。V5.3 对本 SHA 的客户端制品验收及短停库矩阵未提供本项运行时闭环。

其他 AC-082 manifest 项 / Other AC-082 manifest items: HTTP、gRPC 各含拒绝频道、私密频道、加密频道、坏 JSON、二进制入口拒绝和私密动态，共 12 条；与 4 条 C2C/C2G 入口负例分开核验。明文正例可复用既有获准业务面，不改变私聊检测政策。
