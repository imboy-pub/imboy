# IMBoy 后端文档

> 本目录是 `imboy` 后端仓库的技术文档真源。面向开发、部署、集成、审计和维护；营销介绍请看 [imboy.pub](https://imboy.pub/)，轻量部署入口请看 [Wiki](https://github.com/imboy-pub/imboy/wiki)。

## 按目标开始

| 目标 | 入口 |
|---|---|
| 理解项目全貌（三端怎么组成） | [核心业务概念](./concepts/) · [三端 API 对齐](https://github.com/imboy-pub/imboy/blob/main/docs/api-contracts/three-platform-alignment.md) |
| 查一个术语的准确含义 | [术语表](./glossary.md) |
| 本地跑通后端（零基础，一条命令） | [零基础本地上手](./guides/operations/deployment/local-quickstart.md) → [本地开发指南](./guides/operations/deployment/local-development.md) |
| 生产部署 | [部署 README](https://github.com/imboy-pub/imboy/blob/main/deploy/README.md) → [Day-1 部署](./guides/operations/deployment/day1-quickstart.md) |
| 通话（LiveKit RTC/TURN）部署运维（一期 App 好友一对一 `rtc` 默认允许、可显式关闭；群通话仍锁定，部署与真实双端验收另行核对） | [LiveKit 单服务运行手册](./guides/operations/deployment/livekit-single-service-runbook.md) · [产品边界](./product/packaging-contract.md#95-app-一对一-rtc-与群通话边界) |
| 备份、恢复、升级 | [备份恢复](./guides/operations/deployment/backup-restore.md) · [升级手册](./guides/operations/upgrade-runbook.md) |
| 对接 REST / WebSocket | [API 格式](./reference/api-format.md) → [REST API 目录](./reference/rest-api-v1-catalog.md) → [WebSocket 协议](./reference/ws-protocol-contract.md) |
| 理解后端架构 | [架构总览](./architecture/overview.md) → [模块地图](./architecture/module-map.md) → [分层速查](./architecture/module-layer-cheatsheet.md) · [跨车道工程纪律](https://github.com/imboy-pub/imboy/blob/main/docs/engineering/engineering-guardrails.md)（engineering/ 不在 docs-site 同步白名单，走 GitHub 源） |
| 使用 ECC 工程提示词 | [四仓 ECC Prompt Library](https://github.com/imboy-pub/imboy/blob/main/docs/prompts/README.md) · [后端案例](https://github.com/imboy-pub/imboy/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |
| 对接附件上传/下载 | [direct-v1 直传协议](./architecture/attachment-direct-transfer-v1-protocol.md)（协议族，与旧 V5 并存）· [附件生命周期 V5 合同](./architecture/attachment-lifecycle-v5/02-main-plan.md) · S3 直传改造计划族（V2.x，`docs/architecture/`，实施状态以各计划自标为准） |
| 审核 E2EE / 合规（E2EE 为二期域，一期 `phase1_delivery` 默认关闭） | [E2EE 概念](./concepts/e2ee.md) → [E2EE 协议](./reference/e2ee-protocol-specification.md) · [E2EE 政策](./compliance/e2ee-policy.md) · [E2EE 可见性矩阵](./compliance/e2ee-visibility-matrix.md) · [管理端消息访问](./security/admin-message-access.md) · [已知泄露密钥处置](./security/KNOWN_LEAKED_KEYS.md) · [PostgreSQL AES 密钥轮换](./guides/security/postgre-aes-key-rotation-runbook.md) · [等保清单](./compliance/mlps2-checklist.md) |
| 当前正在做什么 | [路线图](https://github.com/imboy-pub/imboy/blob/main/ROADMAP.md) · [CHANGELOG](https://github.com/imboy-pub/imboy/blob/main/CHANGELOG.md) |
| 查看历史结论 | [已归档](https://github.com/imboy-pub/imboy/blob/main/docs/archive/README.md) |

## 文档分类

| 分类 | 回答的问题 | 目录 |
|---|---|---|
| 概念 | 核心业务实体是什么、边界在哪？ | [concepts](./concepts/) |
| 教程 | 我怎样从零做出一个可运行结果？ | [tutorials](./tutorials/) |
| 操作指南 | 我怎样完成部署、备份、测试或发布？ | [guides](./guides/) |
| 参考 | 参数、接口、协议和错误码是什么？ | [reference](./reference/) · [术语表](./glossary.md) · [micro-community 合同](./reference/contracts/micro-community-api-contract-v1.md) · [JPush 供应商合同](./reference/jpush-provider-contract.md) |
| 契约 | 某个域的 API 契约与三端对齐？ | [api-contracts](https://github.com/imboy-pub/imboy/tree/main/docs/api-contracts) |
| 解释 | 为什么采用这种架构或安全设计？ | [explanation](./explanation/) · [architecture](./architecture/overview.md) |
| 业务与合规 | 产品边界、商业、安全披露是什么？ | [business](./business/service-offering.md) · [商业策略分析（2026-06 时点）](./business/ai-era-monetization-strategy-2026-06.md) · [竞品能力路线图（2026-06 时点）](./business/im-competitor-capability-roadmap-2026-06.md) · [compliance](./compliance/e2ee-policy.md) · [legal](https://github.com/imboy-pub/imboy/tree/main/docs/legal) · [隐私政策模板](./legal/privacy-policy-template.md) · [软著申请指南](./legal/software-copyright-application-guide.md) · [支付宝/微信集成（S4）](./guides/payment/s4-alipay-wechat-integration.md) |
| 私有化交付材料 | 交付包怎么打、现场运行手册怎么写、供应链口径是什么？ | [交付包](https://github.com/imboy-pub/imboy/blob/main/docs/deliver/deliver-pack.md) · [运行手册模板](https://github.com/imboy-pub/imboy/blob/main/docs/deliver/runbook-template.md) · [供应链](https://github.com/imboy-pub/imboy/blob/main/docs/deliver/supply-chain.md)（deliver/ 不在 docs-site 同步白名单，走 GitHub 源） |
| 决策与过程 | 方案、审计和阶段性结论是什么？ | [adr](https://github.com/imboy-pub/imboy/blob/main/docs/adr/README.md) · [archive](https://github.com/imboy-pub/imboy/blob/main/docs/archive/README.md) |

判断规则：教技能是「教程」，办事情是「指南」，查事实是「参考」，讲原理是「解释」。AI 执行计划、审查报告、测试报告和一次性测试材料保存在仓外，不进入 Git 或交付包。

### 目录口径备注

- 操作手册主阵地是 `guides/operations/`；`docs/runbooks/` 收运行手册；`docs/ops/support-matrix.md` 为支持矩阵（被 `scripts/checks/release/check_release_consistency.sh` 引用，位置固定）。
- `adr/` 收编号 ADR；E2EE v2 体系（`guides/e2ee/v2/`）内部的编号 ADR 属于该体系，不并入。
- 稳定架构和接口合同使用 `architecture/`、`api-contracts/`、`reference/`；可复用的 AI/ECC 提示词模板放在 `prompts/`，一次性任务计划、审查报告、测试报告和运行证据仍放仓外；自动化测试源码及必要合成 fixture 与代码一起维护。
- 执行计划和 run 证据放在仓外目录；验收工具显式接收计划与 run 路径，禁止依赖开发者机器上的固定路径。

## 内容状态标注（四态）

重要文档必须在头部或相关小节明确状态，**禁止混写**：

| 状态 | 含义 |
|---|---|
| CURRENT | 代码已实现且文档描述与代码一致 |
| TARGET | 已确定但尚未完全实现的目标设计 |
| HISTORICAL | 历史记录（保留决策价值，标 `Superseded by:` 指向继任文档） |

实施计划及其执行记录保存在仓外；仓内的 `TARGET` 仅描述需要持续维护的产品设计，不用于保存 AI 任务安排或验收成绩。产品设计被取代时，标明继任文档；失去维护价值的重复内容应删除。

## 真源与发布关系

- **代码事实**：以 `src/`、`api/openapi.yaml`、`api/asyncapi.yaml`、`deploy/` 和可执行测试为准。
- **后端文档真源**：本目录 `imboy/docs/`；[GitHub Pages](https://imboy-pub.github.io/imboy/) 由 CI 构建发布，不在站点副本上直接改文档。
- **客户端文档**：见相邻仓库 [`imboyapp/docs`](https://github.com/imboy-pub/imboy-flutter/tree/main/docs)；管理后台、SDK 和插件分别维护自己的 README/文档。三端共享的术语与 API 对齐以本仓 [术语表](./glossary.md) 与 [三端 API 对齐](https://github.com/imboy-pub/imboy/blob/main/docs/api-contracts/three-platform-alignment.md) 为准。
- **Wiki**：只保留用户和运维最常用的短入口；详细协议、内部架构、审计证据不在 Wiki 复制。
- **产品官网**：只负责定位、能力和商业信息，不承担 API 或部署契约。

## 更新规则

1. API 或 WebSocket 变更，先更新机器可读契约，再更新对应参考文档和客户端说明。
2. 部署命令、环境变量或端口变更，同时更新 `deploy/` 与操作指南，并验证命令可执行。
3. 安全、合规和产品能力只写已实现或明确标注状态的事实；不要把规划写成现状。
4. 新文档先判断能否并入现有页面；AI 计划、审查与测试报告、一次性材料移到仓外，不进入 `archive/`。仍有维护价值的历史产品说明才保留在仓内归档目录。
5. 不提交生产数据、真实密钥、个人联系方式和环境专属配置。
6. 新术语先查[术语表](./glossary.md)：有则复用，无则先在术语表立项再写正文。

写作规范、模板和 CI 约束见 [documentation-system](https://github.com/imboy-pub/imboy/blob/main/docs/documentation-system/README.md)。

## 常用命令

```bash
cd imboy
make compile
IMBOYENV=local make run
make eunit
make dialyze
```

完整开发与部署步骤以仓库根目录 [README](https://github.com/imboy-pub/imboy/blob/main/README.md) 和 [deploy/README](https://github.com/imboy-pub/imboy/blob/main/deploy/README.md) 为准。
