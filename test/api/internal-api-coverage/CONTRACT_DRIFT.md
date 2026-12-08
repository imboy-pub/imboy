# CONTRACT_DRIFT — Internal API 合同漂移台账（RUN intapi-cov-20261208T1250Z）

> 判定基准：Handler/Logic 实际行为为最终真值；OpenAPI/manifest/文档与之不一致处记 DRIFT。
> 处置纪律：只记录不改业务行为；测试按 Handler 真值断言并标注 DRIFT 编号。

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-001 | OPEN | 文档面 | README §7 称"通用 15 个稳定错误码"，manifest.yaml 列 16 个 stable_error_codes | manifest.yaml:582-587 vs api/internal/v1/README.md §7 | 待 A1 印证 handler 实际可返回码集合后定案（可能 README 少计 1，如 cs_session_required） |
| CD-002 | OPEN | 执行文档 | `make eunit-local` 目标不存在（历史注释/外部文档仍引用）；实际入口 `make eunit t=<module>` | Makefile:151-152 注释；grep 无目标定义 | 无需改代码；本 RUN 台账已更正 |
| CD-003 | OPEN | 任务书入口 | `src/api/enterprise_internal_boundary.erl` 实际位于 `src/logic/` | 文件系统实测 | 无需改代码；盘点已按实际路径 |

（A1-a/b/c 返回后继续追加 handler vs OpenAPI 参数级 drift）
