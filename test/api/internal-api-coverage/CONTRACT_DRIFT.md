# CONTRACT_DRIFT — Internal API 合同漂移台账（RUN intapi-cov-20261208T1250Z）

> 判定基准：Handler/Logic 实际行为为最终真值；OpenAPI/manifest/文档与之不一致处记 DRIFT。
> 处置纪律：只记录不改业务行为；测试按 Handler 真值断言并标注 DRIFT 编号。

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-001 | OPEN | 文档面 | README §7 称"通用 15 个稳定错误码"，manifest.yaml 列 16 个 stable_error_codes | manifest.yaml:582-587 vs api/internal/v1/README.md §7 | 待 A1 印证 handler 实际可返回码集合后定案（可能 README 少计 1，如 cs_session_required） |
| CD-002 | OPEN | 执行文档 | `make eunit-local` 目标不存在（历史注释/外部文档仍引用）；实际入口 `make eunit t=<module>` | Makefile:151-152 注释；grep 无目标定义 | 无需改代码；本 RUN 台账已更正 |
| CD-003 | OPEN | 任务书入口 | `src/api/enterprise_internal_boundary.erl` 实际位于 `src/logic/` | 文件系统实测 | 无需改代码；盘点已按实际路径 |

（A1-a/b 已返回；A1-c 待返回后继续追加 INT-33..56 段）

## A1-a 段（INT-01..14 + INT-44 + GI-31，2026-12-08T21:2xZ）

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-004 | OPEN(重大) | GI-31 | OpenAPI body 为结构化对象 `{iss,ext_org,ext_sub,iat,exp,nonce,aud,signature,code_challenge}`，handler 实际读平面字段 `assertion/assertion_signature/code_challenge/code_challenge_method`（9 行文本断言）——字段名整体错位 | `enterprise_sso_issue_handler.erl:26-29` vs `openapi-internal.bundle.yaml:21343+` | 测试按 handler 真值断言；OpenAPI 修订呈属主拍板 |
| CD-005 | OPEN | GI-31 | OpenAPI `code_challenge` 43..128 vs handler 硬限恰 43 字节 | params-a.md §GI-31 | 同上 |
| CD-006 | OPEN | GI-31 | OpenAPI `X-Imboy-Organization` required=true，但冻结表 GI-31 双域（ib_int_ 腿该头可选） | routes 表 domain=application_and_integration | 测试按双域语义 |
| CD-007 | OPEN | GI-31 | 六个错误码（assertion_*/audience_mismatch/organization_mismatch）不在 manifest stable 码表，且用独立信封（message=code） | params-a.md §GI-31 | 登记；README 15/16 计数（CD-001）一并核对 |
| CD-008 | OPEN | INT-12 | manifest events_whitelist 4 值 vs 代码 8 值（+delivered/read/user.mapping.changed/cs.session.changed） | `enterprise_webhook_logic.erl:77-91`；OpenAPI 与代码一致 | manifest 落后，建议更新 manifest（属主拍板） |
| CD-009 | OPEN | INT-09/10 | OpenAPI msg_type enum `[text,file]` vs handler 支持 `text/file/image/link_card/business_action_card`（V3-23） | `enterprise_message_*`（params-a.md） | 测试覆盖 5 值全谱 |
| CD-010 | OPEN(行为面) | INT-09/10 | sender_mode 实际接受 `system`（ibs_ 域）——OpenAPI enum 与冻结表 sender_mode=application_human 均未含 | `enterprise_message_logic.erl:222-223` | system 态测试按真值；合同三方对齐呈属主 |
| CD-011 | OPEN(轻) | INT-02 | OpenAPI 未声明 external_user_id 长度界；handler 硬限 1..256 字节 | params-a.md §INT-02 | 测试按 handler 界 |
| CD-012 | OPEN(轻) | INT-14 | OpenAPI 三字段仅 type:string；handler 硬限 `oa_sso_` 8..128 / https≤2048 禁 fragment / nonce 16..128 | params-a.md §INT-14 | 测试按 handler 界 |

## A1-b 段（INT-15..32，2026-12-08T21:2xZ）

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-013 | OPEN | INT-23 | status 参数 OpenAPI 声明 enum，但非法值静默折成不过滤（无 400） | `enterprise_webhook_logic`（params-b.md §INT-23） | 测试按真值（静默不过滤）；合同修订呈属主 |
| CD-014 | OPEN(信息) | INT-16/17/23 vs 24/26/27/28/30 | 响应分页信封键两方言（page_size vs limit） | params-b.md 分页方言表 | 不改行为；矩阵登记 |
| CD-015 | OPEN(信息) | INT-19 | PATCH 额外键静默丢弃（allowlist 外无 400） | params-b.md §INT-19 | UNKNOWN_FIELD 场景按真值断言 |
| CD-016 | OPEN(信息) | INT-21/22 | INT-21 DELETE body 进 digest 但被忽略；INT-22 purge 后 usage 指标复用 file.confirmed 事件 | params-b.md | 登记 |

## IMPLEMENTATION_DEFECT 候选（代码读证，待 HTTP 复现后定案）

| ID | 状态 | API | 描述 | 证据 | 复现计划 |
|---|---|---|---|---|---|
| IDEFC-001 | CANDIDATE | INT-16 | ibs_ 域请求 → logic 硬取 `application_id`（ibs_ Ctx 无此键）→ badarg 500；与 routes 双域声明矛盾 | `enterprise_directory_repo:page_mappings_tx/5`（params-b.md §INT-16） | P05 阶段真 HTTP ibs_ 腿复现（预期 500/错误信封取证） |
| IDEFC-002 | CANDIDATE | INT-16 | body workspace_id 过滤不生效：SQL 只按 org+app 过滤，workspace_id 仅进游标绑定，行集不收窄；且无 INT-17 同款边界校验 | 同上 | P05 阶段双 workspace 夹具复现（跨 W 行集不收窄取证） |
