# E2EE 与一期交付的安全边界

本文说明部署和消息域的边界，不记录运行成绩，也不构成安全认证或发布资格。

## 一期部署

选择 `phase1_delivery` 时，E2EE、AI 助手、Bot 产品、群通话（`rtc_group`）、直播、Agent Hub 和 MCP 仍受交付锁关闭。App 好友一对一 RTC（`rtc`）已选入编译清单且运行时预设默认允许，仍接受 `features.rtc=false`；访客/Web 坐席及 C2S 音视频不在本次开放范围。编译包含、运行时允许与真实双端验收须分别核对，见[打包契约 §9.5](../product/packaging-contract.md#95-app-一对一-rtc-与群通话边界)。

一期预设的消息存储为 `archived`、`e2ee_mode=disabled`，允许消息检索和导出。这些设置来自 [imboy_profile_preset.erl](https://github.com/imboy-pub/imboy/blob/main/src/lib/imboy_profile_preset.erl)，有效策略由 [imboy_policy.erl](https://github.com/imboy-pub/imboy/blob/main/src/lib/imboy_policy.erl) 与功能授权共同决定。配置项不能替代 HTTP、WebSocket、后台任务和客户端入口的关闭验收。

一期普通消息不具有客户端端到端加密保证，获授权的服务端处理链路可以接触正文。传输加密、服务端存储加密、密钥管理、组织权限和附件授权是不同层面的能力；关闭 E2EE 不表示可以关闭这些保护，也不能宣称服务端对所有消息“零知识”。实际 TLS 边界取决于部署配置。

消息保留与附件保留分别按各自策略执行，不能把消息预设的滚动保留天数当作企业附件删除期限。

## 保留的二期实现

E2EE 协议定义见 [协议规范](./e2ee-protocol-specification.md)，部署策略与审计密钥边界见 [E2EE 策略](../compliance/e2ee-policy.md)。协议的设计属性不等于某个客户端、消息域或部署实例已经完成安全验收。

- 真人消息、AI 会话、举报摘录、企业托管消息及审计处理必须分别说明谁能够读取正文，不能用某一域的加密属性代表全部数据流。
- 合规或审计模式必须明确额外密钥持有者与解密权限，不能宣传为“仅通信双方能读”。
- 关闭二期能力不授权解密或迁移已有密文。历史密文的兼容性、读取及不兼容写入必须按实际客户端和服务端合同验证。
- 前向保密、攻破后恢复、身份绑定、密钥轮换和群历史访问属于不同保证，不能相互替代。

## 对外说明与维护

对外说明须绑定实际 profile、消息域、平台和密钥持有者。不要使用“服务端从不接触任何明文”“服务器被攻破也无法解密任何历史消息”等覆盖所有模式的绝对措辞。

运行测试、攻击复测、代码审查和恢复演练的证据保存在仓外，并绑定冻结提交与产物哈希。历史候选的通过数量、单元测试或协议描述不能替代当前端到端验收。

安全问题报告入口见 [SECURITY.md](https://github.com/imboy-pub/imboy/blob/main/SECURITY.md)。本参考不复制旧执行报告、竞争产品比较、销售周期或安全认证承诺。

## 企业单聊（组织级直聊）补充说明

本节只补充企业单聊消息域的行为，不改变上述一期 E2EE 锁定结论（`e2ee_mode=disabled` 与 `phase1_delivery` 交付锁保持原样）。

部署整体关闭 E2EE（`storage_mode=disabled`，`imboy_policy:e2ee_disabled/0` 为真）时，默认构建的企业单聊与个人单聊处于同一保护级别：允许明文传输与存储，服务端审计只暴露元数据，对外不得宣称企业单聊正文已端到端加密；检索仅作用于该会话内的明文消息。

部署未整体关闭 E2EE 时（`e2ee_disabled/0` 为假，包括 `storage_mode=secure_e2ee`/`compliance_e2ee` 或 `e2ee_mode=required`/`compliance`），企业单聊必须从第一条消息起携带 E2EE 信封（`e2ee` 逐设备密文，服务端不解密、不落明文）；明文消息一律拒绝并返回 `encrypted_message_required`，不存在“先明文、出现过密文后再加锁”的降级路径。此种部署下服务端无法检索企业单聊正文，检索接口只匹配 `e2ee IS NULL` 的明文行。

企业单聊沿用既有 C2C Journal 受理、设备 ACK 与离线补拉链路，域标记由服务端写入事件与消息行（`conversation_kind=organization_direct` + `conversation_id`）；个人单聊的列表、历史、检索、离线与同步路径均排除企业单聊行。T22 的 E2EE 验收只在两端显式启用 E2EE 的部署与设备上进行。
