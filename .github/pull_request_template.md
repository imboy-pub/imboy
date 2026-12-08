# Pull Request — imboy (Erlang Backend)

> 历史：源出 `.claude/plans/quality-loop.md` v1.3 T4.5（计划已收编归档于 commit 209004c0e；现行工程体系见 `docs/reference/engineering/ai-engineering/`）

## 摘要 / Summary

<!-- 一句话说明本 PR 解决什么问题 -->

## 改动类型 / Type of Change

- [ ] 🐛 Bug fix（非破坏性）
- [ ] ✨ Feature（新增功能）
- [ ] 💥 Breaking change（API 契约变更，需升 major version）
- [ ] 📝 Docs（文档/codemap 更新）
- [ ] 🔧 Refactor（不改行为）
- [ ] ⚡ Performance
- [ ] ✅ Tests / 🧪 CI

## 自检清单 / Self-Review

### 编码规范

- [ ] 已遵守 [CONVENTIONS.md](../docs/CONVENTIONS.md) 6 条不可妥协规则（ID/时间/字段命名/错误响应/分页/命名）
- [ ] UTF-8 字符串带 `/utf8` 后缀（如 `<<"操作成功"/utf8>>`）
- [ ] SQL 全部 `elib_pg` 参数化（防注入）
- [ ] 无新 `behavior` 写法（统一英式 `behaviour`）
- [ ] 无新 `if` 表达式（用 `case`）

### 质量门（自动跑，但请提前自查）

- [ ] `make lint-erlang` 通过 / 无新增违规（ratchet 上限 8824）
- [ ] `make dialyze` 通过 / 无新警告
- [ ] `make xref-strict` 通过
- [ ] `make eunit` 全绿
- [ ] `make format-check` 通过
- [ ] 验证证据合规：SKIP/空测试集/测试未执行/环境不完整不判 PASS；独立验证判定落 `evidence/verdict.json`（最小 schema 见 `docs/reference/engineering/ai-engineering/VERIFICATION_POLICY.md`）
- [ ] 版本 bump PR：核对 `docs/reference/engineering/ai-engineering/ENGINEERING_MAP.md` 是否需随版本刷新（工程地图修订责任）

### 契约变更（如适用）

- [ ] 改动了 `api/openapi.yaml` → PR 描述中说明影响 + oasdiff PR check 已 review
- [ ] 改动了 `api/proto/imboy.proto`（实际 src/imboy.proto） → 已跑 `make compile` + 通知 imboyapp/admin codegen 同步
- [ ] **Breaking change** → 已升 major version + 在 description 中详细说明客户端迁移路径

### 文档

- [ ] 改动 src 后超 14 天未跑 codemap → 跑过 `/update-codemaps`（doc-updater agent）
- [ ] 改动 README/CHANGELOG → 已遵循 imboy/CLAUDE.md 双语规则（中文权威 + English 同 PR）

### 安全

- [ ] 无 hardcoded credentials（gitleaks ratchet 8）
- [ ] 用户输入已验证（参数化 SQL + 业务规则校验）
- [ ] 端点 JWT 认证（除 open 路由）

## 关联 / Related

- Issue: #
- 主计划任务: <!-- 如 T3.6 / T5.1 -->
- 相关 PR (imboyapp / admin): <!-- 跨仓改动需链接 -->

## 测试计划 / Test Plan

<!-- 复现步骤 / 影响范围 / 回归测试覆盖 -->

## CI 触发的检查

本 PR 会自动跑（详见 `.github/workflows/`）：
- `quality.yml` → erlang-lint (elvis) + contract-lint (redocly) + oasdiff-breaking + secrets-scan
- `sonar.yml` → SonarCloud 扫描（含 coverage trend）
- `codemap.yml` → codemap freshness check（PR paths 触发）
- `backend-ci.yml` → build + eunit + dialyze（业务 CI）

合并前所有上述 status check 必须 ✅。

## 工程规则治理变更 / Engineering Governance Changes

- [ ] 新增/修改规则时已填写 Rule ID、Owner、Priority、Scope、Rationale 和唯一权威来源。
- [ ] 自动化规则已同步更新 checker、正向/负向测试和 Workflow 映射。
- [ ] 删除测试或修改覆盖率配置时，已由 maintainer 添加 `test-assurance-approved`，并填写下方理由。
- [ ] 修改 Ratchet 基线时，已由 maintainer 添加 `ratchet-baseline-approved`，并登记基线变更证据。

**Rule IDs changed:** <!-- 如不适用填写 NONE -->

**Test assurance rationale:** <!-- 如不适用填写 N/A；适用时说明替代测试及覆盖影响 -->

**Baseline change record:** <!-- 如不适用填写 NONE；适用时填写唯一记录 ID -->
