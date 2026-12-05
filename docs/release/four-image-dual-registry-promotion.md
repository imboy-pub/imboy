# IMBoy 四镜像双仓正式发布 Runbook

本文用于执行 `Promote four images to both registries` 手动工作流。它不替代 #122/#125 的候选构建、双架构运行验收，也不代表镜像已经发布。

## 1. 发布前提

- `main` 已包含四镜像候选验收、Release Identity、双架构验收和双仓晋升工作流。
- 存在与仓库 `VERSION` 完全一致的 Git tag `vVERSION` 和 GitHub Release。
- 对应 Release 只上传经审核的公开证据包；不得上传未脱敏原件。原始安全/隐私审计 PDF 和内部收据必须保留在独立的审核人专用存储中。
- 对应 Release 上传唯一资产 `imboy-release-evidence-VERSION.tar.gz`。
- GitHub 仓库 Environment `dockerhub-production` 已设置 required reviewers。
- Environment secrets 已配置 `DOCKERHUB_USERNAME`、`DOCKERHUB_TOKEN`；不得把凭据写入仓库、Release Evidence 或 Actions 输入。
- 发布操作人已确认 GHCR 四镜像候选在 AMD64、ARM64 上通过原生运行验收。

## 2. 生成并审核 Release Evidence

证据包必须包含且仅包含一个 `release-evidence.json`，以及该 JSON 引用的普通文件附件。压缩包路径必须相对、无 `..`，不允许符号链接/硬链接。解包总大小不得超过 100 MiB，成员数不得超过 2048。

可从仓库模板 [`release-evidence.template.json`](./release-evidence.template.json) 复制起始结构。模板中的 `PENDING`、占位版本和占位 digest 都会被校验器拒绝；必须由责任人按实际情况填写，不能将模板直接作为正式证据包。

JSON 顶层字段：

- `public_disclosure`: 必须为 `status: APPROVED`，包含审核人 `reviewer`、日期 `approved_on` 和明确的 `scope`。审核人必须逐字段检查 JSON，并逐个检查所有入包附件，确认它们是可公开的脱敏副本或公开证明。缺少该审批时校验器失败关闭。

- `schema_version`: 整数 `1`。
- `version`: 与正式 `VERSION` 完全一致。
- `images`: 按 `release_promote.sh` 参数顺序记录 Backend、Admin、Widget、PG18 四个完整 GHCR `image@sha256:<64 hex>` 引用，必须与工作流输入完全一致。
- `operating_scope`: 明确目标发行地区、分发渠道和运营主体。
- `reviews`: 对以下 11 项逐项给出审核结论：`website_filing`、`app_filing`、`public_security_filing`、`graded_protection`、`security_assessment`、`operating_license`、`content_service_license`、`privacy_impact_assessment`、`privacy_compliance_audit`、`cross_border_arrangement`、`channel_materials`。

每项 review 必须包含 `status`、`basis`、`responsible_party`、`verified_on`、`review_due_on`。`READY` 还必须包含 `evidence_path`、`evidence_sha256` 和 `material_valid_until`。确实不适用时使用 `NOT_APPLICABLE_WITH_BASIS` 并写明依据；不得为了通过门禁而猜测适用性。日期使用 UTC `YYYY-MM-DD`，审核有效期必须覆盖发布当天。附件 SHA-256 必须与文件实际内容一致。

证据包示意结构：

```text
imboy-release-evidence-VERSION.tar.gz
├── release-evidence.json
└── attachments/
    ├── review-website-filing.pdf
    └── review-security-assessment.pdf
```

## 3. 从 Release Identity 取得镜像输入

在对应候选发布的 GitHub Actions `Release Identity (four images)` job summary 中复制以下四个不可变引用，不得手工改写 digest，也不得传入 tag：

| workflow_dispatch 输入 | Release Identity 输出 | GHCR 仓库 |
|---|---|---|
| `backend_ref` | `BACKEND_REF` | `ghcr.io/imboy-pub/imboy-backend` |
| `pg18_ref` | `PG18_REF` | `ghcr.io/imboy-pub/imboy-pg18` |
| `admin_ref` | `ADMIN_REF` | `ghcr.io/imboy-pub/imboy-admin` |
| `widget_ref` | `WIDGET_REF` | `ghcr.io/imboy-pub/imboy-widget` |

## 4. 执行正式晋升

1. 打开 GitHub Actions → `Promote four images to both registries`。
2. 选择 `Run workflow`，使用已审核的 `vVERSION` 对应分支/tag。
3. 将 `confirm_production` 明确选择为 `YES`（默认 `NO`），填写 VERSION 和四个 GHCR digest 引用。
4. 提交后先由无 Registry 写权限的 `validate` Job 校验 Release Evidence 和四个 digest 输入，并将已验证的公开版证据暂存为 7 天有效的 Actions Artifact；该 Artifact 在公开仓库中仍可被有仓库读取权限的用户下载，不具有私密性。
5. `promote` Job 随后请求 `dockerhub-production` Environment 审批；审批人核对 Release Evidence、镜像 digest 和目标版本。只有审批通过后，具有 `packages: write` 的 Job 才会启动并加载 Registry 凭据。
6. 审批通过后，工作流依次执行：输入校验 → 下载/安全解包证据 → 完整证据校验 → GHCR 晋升 → Docker Hub 登录 → Skopeo `--all --preserve-digests` 复制 → 对 GHCR 与 Docker Hub 共八个版本引用逐一验证 `linux/amd64` 和 `linux/arm64` manifest → 双仓 digest 核验 → 上传 JSON receipt。任一 Registry 镜像缺少任一平台时，流程必须在生成收据前失败。

工作流不会重建镜像。它拒绝浮动 tag、错误仓库、证据过期、附件摘要不匹配、已有冲突版本标签和任何无法确认目标标签缺失的 Registry 错误。

## 5. 成功判定

只有当工作流同时生成 `dual-registry-receipt.json` 和 `registry-platform-receipt.json`，且两份收据的 `version` 一致、前者 `all_digests_match: true`、后者 `all_platforms_present: true`，并且分别包含完整的四镜像 digest 项与八个 Registry 平台项，才可声明四镜像双仓双架构验收通过。任一文件缺失、版本不一致或布尔结果为 false，都不得宣布发布完成。保存 Actions run URL、两份 receipt artifact、Release Evidence 和候选 Release Identity 作为同一发布审计记录。

该收据证明两个 Registry 的 manifest digest 一致，不单独证明生产 ECS 部署、数据库备份恢复、升级回滚或业务可用性；这些仍需部署环境的独立验收记录。

## 6. 失败恢复

- GHCR 晋升前失败：不发生 Registry 写入；修复证据/输入后重新触发。
- GHCR 晋升成功、Docker Hub 复制失败：不要重建镜像或换 digest；使用同一 VERSION 和同一组 digest 重试。脚本会接受相同 digest 的幂等目标，拒绝冲突标签。
- 四镜像中部分复制成功：仍使用同一组 digest 重试，直到四个 Docker Hub 标签全部匹配；不得删除或覆盖已有标签来“清理”。
- digest 核验失败：停止宣布发布完成，保留日志与已成功目标状态，查明原因后使用相同候选摘要恢复。
- 任何凭据泄露或权限异常：立即撤销/轮换对应 token，并检查 GitHub Environment 与 Actions 审批记录。

## 7. 不允许的操作

- 不得跳过 Environment 审批或 Release Evidence 门禁。
- 不得把 `latest`、版本 tag 或其他可变引用当作候选输入。
- 不得在发布失败后重新 build 并复用同一 VERSION。
- 不得覆盖 digest 不同的现有 GHCR / Docker Hub 标签。
- 不得把 CI 通过、候选构建成功或工作流已合并表述为真实双仓发布完成。

发布成功后必须同时归档两个机器可读文件：`dual-registry-receipt.json`（四镜像 GHCR/Docker Hub manifest digest 一致性）和 `registry-platform-receipt.json`（GHCR 与 Docker Hub 八个版本引用的 AMD64/ARM64 完整性）。两者由同一个 Actions Artifact 保存；任一文件缺失都应使上传步骤失败。

### Public evidence disclosure and Registry write permission isolation

The workflow separates evidence preflight from Registry mutation. An authorized reviewer must explicitly approve the public disclosure scope in `public_disclosure`; this approval covers every JSON field and every included file. A hash proves integrity only, not redaction or permission to publish. The `validate` job has only `contents: read`, downloads and safely validates the operator evidence, then transfers the extracted evidence through a seven-day private Actions artifact. Only the dependent `promote` job receives `packages: write` and enters the `dockerhub-production` Environment. The promotion script repeats the evidence validation immediately before GHCR writes.

生产权限边界：顶层仅授予 `contents: read`；证据预检 Job 也仅有 `contents: read`。`packages: write` 仅授予受 `dockerhub-production` Environment 保护的 `promote` Job。不得将写权限提升到 workflow 顶层。

The public validated-evidence handoff artifact is retained for seven days so a normal human approval delay does not invalidate the preflight. Because this repository is public, the artifact is readable by repository readers and is not private; confidential originals must remain in reviewer-only storage. If approval exceeds that window, the workflow fails closed and the operator must rerun preflight; it must not bypass approval or reuse stale evidence.

## 0. Read-only production readiness preflight

Before assembling the operator-reviewed Release Evidence bundle, run the manual
GitHub Actions workflow **Docker Hub production readiness preflight**. It uses
the protected `dockerhub-production` Environment, so required reviewers must
approve the job before Environment secrets are made available.

Inputs are copied verbatim from the matching Release Identity summary: VERSION
and the four immutable GHCR `image@sha256:<64 hex>` references. The workflow:

1. Checks VERSION against the checked-out main VERSION and validates all four
   repository-qualified digest references.
2. Inspects all four GHCR digests using read-only package permission.
3. Requests Docker Hub repository tokens scoped to `pull,push` for
   `imboy/backend`, `imboy/pg18`, `imboy/admin`, and `imboy/widget`.
4. Verifies the token's repository-specific granted actions include both
   `pull` and `push`, and verifies each Docker Hub repository exists.
5. Checks the requested Docker Hub VERSION tag using a read-only manifest HEAD: an absent tag is ready for first publication, an identical digest is idempotently ready, and a conflicting digest blocks preflight.
6. Uploads a 90-day JSON preflight receipt.

This preflight has only `contents: read` and `packages: read`. It does not
write Registry tags, create a release, or prove that an image push will succeed.
The final proof remains the actual protected promotion workflow followed by
the dual-registry digest and eight-manifest platform receipts. A successful
preflight is not a production publication receipt.

Required Environment secrets: `DOCKERHUB_USERNAME`, `DOCKERHUB_TOKEN`.
Configure required reviewers on `dockerhub-production`; the workflow can
confirm credential-backed repository access only after those reviewers approve.

## 2.1 Build the validated evidence archive locally

After reviewers complete the evidence JSON and attach actual supporting files, run:

```bash
python3 scripts/release/build_release_evidence_bundle.py ./release-evidence/release-evidence.json "$(cat VERSION)" "$BACKEND_REF" "$ADMIN_REF" "$WIDGET_REF" "$PG18_REF" --output "imboy-release-evidence-$(cat VERSION).tar.gz"
```

The builder invokes the same validator used by the protected promotion workflow. It refuses pending reviews, expired review dates, changed image identity, missing or hash-mismatched attachments, symlinks, and oversized bundles. It creates a deterministic archive containing one `release-evidence.json` and only referenced READY attachments. It never invents reviewer decisions or regulatory evidence. Upload the result to the matching `vVERSION` GitHub Release with the exact asset name required by the promotion workflow.
