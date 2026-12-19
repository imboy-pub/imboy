# IMBoy 后端未发布变更明细

对应根目录 [CHANGELOG.md](../../../CHANGELOG.md#unreleased) 的未发布摘要。该明细记录本机 `main` 的固定 Git 范围，不是发版说明、投产报告或 PostgreSQL 停库验收结果。

## 范围与计数

- 起点（上一次修改根目录 `CHANGELOG.md`，不含）：`c1f6a4e7f89772ad3830218b5ac8d35f72b1772a`，2026-12-11。
- 终点（本轮 changelog 编辑前的后端提交，含）：`3272e4d099b5f733123625c8ff572a07ea19657d`，2026-12-19。该范围不含本轮两次 changelog 编辑。
- 提交历史：**626** 个可达提交，其中 **39** 个合并提交、**587** 个非合并提交；只沿第一父提交为 **341** 个（含合并）。
- 净文件差异：**1,475** 条，新增 **603**、修改 **871**、删除 **1**；Git 使用默认相似度检测重命名，本范围未检测到重命名。

净文件差异只比较两个端点。期间新增后又删除、修改后又回退的文件不一定出现在净文件清单；提交表保留范围内每个 Git 提交，可按提交和父提交核对过程。合并提交可能有多个父提交，不将合并与其子分支的文件行数累计为净差异。

## 版本管理

- 当前后端版本由 `VERSION` 声明，`relx.config` 的 release 版本、`deploy/.env.example` 的 `IMBOY_VERSION` 和 Helm `appVersion` 与之对齐，本轮仍为 `1.0.0-alpha.86`。Helm chart 自有 `version` 当前为 `0.1.0`，不等于应用版本；OpenAPI 版本也不作为后端发布号。
- 本地最新可达发布标签 `v1.0.0-alpha.86` 指向 `7b078b268`，不是本轮代码终点。未发布条目只记录变化，不会升级版本或创建、移动标签，也未核对远端发布状态。
- 正式发布由版本标签或显式指定已有标签的 GitHub Actions 工作流启动，校验版本并构建该标签对应的源码；Admin 发布输入另锁定到获准的完整提交。详见[发布工程说明](release-notes.md)和[发布工作流](../../../.github/workflows/release.yml)。

## 如何复核

在后端仓库运行以下只读命令：

```bash
B=c1f6a4e7f89772ad3830218b5ac8d35f72b1772a
H=3272e4d099b5f733123625c8ff572a07ea19657d
git rev-list --count "$B..$H"
git rev-list --count --merges "$B..$H"
git log --topo-order --format="%H %as %P" "$B..$H"
git diff --name-status -M "$B" "$H"
git log --topo-order -m --name-status -M --format="%H %as %P" "$B..$H"
```

最后一个命令可查过程中每个提交的文件变化；`-m` 将合并提交分别与各父提交比较。下方提交表只列 Git 作者日期、是否合并和完整 ID；提交主题与正文以本机 Git 为准。

## 净文件清单

状态：`A` 新增、`M` 修改、`D` 删除、`R` 重命名（本范围为 0）。路径相对于后端仓库根目录。

### 新增（603）

```text
A	.github/workflows/native-otp-292.yml
A	api/components/schemas/client/OrganizationAnnouncement.yaml
A	api/paths/adm/v1/enterprise/announcement-targets.yaml
A	api/paths/api/v1/group-member/eligibility.yaml
A	api/paths/api/v1/organization/announcement-read.yaml
A	api/paths/api/v1/organization/announcement.yaml
A	api/paths/api/v1/organization/announcements.yaml
A	api/paths/api/v1/organization/direct-conversation-message-delete.yaml
A	api/paths/api/v1/organization/direct-conversation-message-revoke.yaml
A	api/paths/api/v1/organization/direct-conversation-messages.yaml
A	api/paths/api/v1/organization/direct-conversation-read.yaml
A	api/paths/api/v1/organization/direct-conversation-search.yaml
A	api/paths/api/v1/organization/direct-conversations.yaml
A	api/paths/internal/v1/announcements.yaml
A	api/paths/internal/v1/directory/department-admins.yaml
A	api/paths/internal/v1/workspace/member-governance.yaml
A	deploy/helm/templates/serviceaccount.yaml
A	docs/architecture/internal-api-ibs-root-contract.md
A	docs/engineering/RELIABILITY_ACCEPTANCE.md
A	docs/engineering/RELIABILITY_AUDIT.md
A	docs/engineering/RELIABILITY_FIX_PLAN.md
A	docs/engineering/RELIABILITY_GAPS.md
A	docs/engineering/be-core-risk-to-test-map.md
A	docs/engineering/deploy-outage-2026-12-14.md
A	docs/engineering/pg30-incremental-evidence-inheritance-20261215.md
A	docs/engineering/pg30-xiaomi-read-rejection-loop-card.md
A	docs/engineering/receipts/pg30acc-bc-window-receipt.json
A	docs/engineering/receipts/pg30acc-scenario-a-receipt.json
A	docs/guides/operations/s2c-pg30.md
A	docs/plans/2026-12-11-otp-292-closeout-v1.md
A	docs/reference/engineering/api-contract-impact-map.yml
A	docs/reference/engineering/generated-code-provenance.yml
A	docs/reference/engineering/license-policy.yml
A	docs/reference/engineering/license-unknown-baseline.yml
A	docs/reference/engineering/rule-rollout-ledger.yml
A	docs/reference/engineering/s2c-actions.tsv
A	docs/reference/engineering/s2c-device-ledger.tsv
A	docs/reference/engineering/s2c-reliability.md
A	docs/reference/engineering/validation-entrypoints.yml
A	priv/migrations/00000322_s2c_delete_tombstone.down.sql
A	priv/migrations/00000322_s2c_delete_tombstone.up.sql
A	priv/migrations/00000323_c2g_device_receipt.down.sql
A	priv/migrations/00000323_c2g_device_receipt.up.sql
A	priv/migrations/00000324_c2c_device_receipt.down.sql
A	priv/migrations/00000324_c2c_device_receipt.up.sql
A	priv/migrations/00000325_c2g_action_journal.down.sql
A	priv/migrations/00000325_c2g_action_journal.up.sql
A	priv/migrations/00000326_group_schedule_remind_wal_ownership.down.sql
A	priv/migrations/00000326_group_schedule_remind_wal_ownership.up.sql
A	priv/migrations/00000327_channel_admin_notice_revision.down.sql
A	priv/migrations/00000327_channel_admin_notice_revision.up.sql
A	priv/migrations/00000328_c2g_dissolution_projection.down.sql
A	priv/migrations/00000328_c2g_dissolution_projection.up.sql
A	priv/migrations/00000329_c2g_member_rejoin_projection.down.sql
A	priv/migrations/00000329_c2g_member_rejoin_projection.up.sql
A	priv/migrations/00000330_c2g_member_alias_projection.down.sql
A	priv/migrations/00000330_c2g_member_alias_projection.up.sql
A	priv/migrations/00000331_group_edit_revision.down.sql
A	priv/migrations/00000331_group_edit_revision.up.sql
A	priv/migrations/00000332_c2g_member_mute_projection.down.sql
A	priv/migrations/00000332_c2g_member_mute_projection.up.sql
A	priv/migrations/00000333_c2g_parent_authority_intent.down.sql
A	priv/migrations/00000333_c2g_parent_authority_intent.up.sql
A	priv/migrations/00000334_c2g_workspace_departure_guard.down.sql
A	priv/migrations/00000334_c2g_workspace_departure_guard.up.sql
A	priv/migrations/00000335_workspace_journal_departure.down.sql
A	priv/migrations/00000335_workspace_journal_departure.up.sql
A	priv/migrations/00000336_workspace_parent_authority_fence.down.sql
A	priv/migrations/00000336_workspace_parent_authority_fence.up.sql
A	priv/migrations/00000337_workspace_parent_lifecycle_recovery.down.sql
A	priv/migrations/00000337_workspace_parent_lifecycle_recovery.up.sql
A	priv/migrations/00000338_organization_journal_departure.down.sql
A	priv/migrations/00000338_organization_journal_departure.up.sql
A	priv/migrations/00000339_channel_parent_authority_fence.down.sql
A	priv/migrations/00000339_channel_parent_authority_fence.up.sql
A	priv/migrations/00000340_c2g_channel_first_admission.down.sql
A	priv/migrations/00000340_c2g_channel_first_admission.up.sql
A	priv/migrations/00000341_channel_feed_write_fence.down.sql
A	priv/migrations/00000341_channel_feed_write_fence.up.sql
A	priv/migrations/00000342_channel_feed_visibility_fence.down.sql
A	priv/migrations/00000342_channel_feed_visibility_fence.up.sql
A	priv/migrations/00000343_channel_feed_creator_fence.down.sql
A	priv/migrations/00000343_channel_feed_creator_fence.up.sql
A	priv/migrations/00000344_channel_feed_workspace_replay_fence.down.sql
A	priv/migrations/00000344_channel_feed_workspace_replay_fence.up.sql
A	priv/migrations/00000345_channel_feed_workspace_posting_fence.down.sql
A	priv/migrations/00000345_channel_feed_workspace_posting_fence.up.sql
A	priv/migrations/00000346_workspace_member_journal_revision_fence.down.sql
A	priv/migrations/00000346_workspace_member_journal_revision_fence.up.sql
A	priv/migrations/00000347_organization_channel_lifecycle_fence.down.sql
A	priv/migrations/00000347_organization_channel_lifecycle_fence.up.sql
A	priv/migrations/00000348_organization_channel_member_fence.down.sql
A	priv/migrations/00000348_organization_channel_member_fence.up.sql
A	priv/migrations/00000349_c2g_member_role_projection.down.sql
A	priv/migrations/00000349_c2g_member_role_projection.up.sql
A	priv/migrations/00000350_enterprise_nonce_wal_cutover.down.sql
A	priv/migrations/00000350_enterprise_nonce_wal_cutover.up.sql
A	priv/migrations/00000351_enterprise_receipt_wal_cutover.down.sql
A	priv/migrations/00000351_enterprise_receipt_wal_cutover.up.sql
A	priv/migrations/00000352_enterprise_organization_lifecycle_fence.down.sql
A	priv/migrations/00000352_enterprise_organization_lifecycle_fence.up.sql
A	priv/migrations/00000353_enterprise_application_directory_fence.down.sql
A	priv/migrations/00000353_enterprise_application_directory_fence.up.sql
A	priv/migrations/00000354_enterprise_organization_member_fence.down.sql
A	priv/migrations/00000354_enterprise_organization_member_fence.up.sql
A	priv/migrations/00000355_enterprise_external_identity_fence.down.sql
A	priv/migrations/00000355_enterprise_external_identity_fence.up.sql
A	priv/migrations/00000356_enterprise_account_fence.down.sql
A	priv/migrations/00000356_enterprise_account_fence.up.sql
A	priv/migrations/00000357_enterprise_journal_origin_scope.down.sql
A	priv/migrations/00000357_enterprise_journal_origin_scope.up.sql
A	priv/migrations/00000358_enterprise_journal_group_origin.down.sql
A	priv/migrations/00000358_enterprise_journal_group_origin.up.sql
A	priv/migrations/00000359_enterprise_journal_channel_origin.down.sql
A	priv/migrations/00000359_enterprise_journal_channel_origin.up.sql
A	priv/migrations/00000360_channel_journal_publish_digest.down.sql
A	priv/migrations/00000360_channel_journal_publish_digest.up.sql
A	priv/migrations/00000361_cs_journal_conversation_ownership.down.sql
A	priv/migrations/00000361_cs_journal_conversation_ownership.up.sql
A	priv/migrations/00000362_cs_journal_seat_ownership.down.sql
A	priv/migrations/00000362_cs_journal_seat_ownership.up.sql
A	priv/migrations/00000363_cs_event_stream_position.down.sql
A	priv/migrations/00000363_cs_event_stream_position.up.sql
A	priv/migrations/00000364_cs_journal_parent_authority.down.sql
A	priv/migrations/00000364_cs_journal_parent_authority.up.sql
A	priv/migrations/00000365_cs_journal_legacy_inventory.down.sql
A	priv/migrations/00000365_cs_journal_legacy_inventory.up.sql
A	priv/migrations/00000366_cs_journal_delivery_ack_fence.down.sql
A	priv/migrations/00000366_cs_journal_delivery_ack_fence.up.sql
A	priv/migrations/00000367_cs_journal_consent_policy_fence.down.sql
A	priv/migrations/00000367_cs_journal_consent_policy_fence.up.sql
A	priv/migrations/00000368_cs_journal_workspace_status.down.sql
A	priv/migrations/00000368_cs_journal_workspace_status.up.sql
A	priv/migrations/00000369_cs_journal_widget_token_fence.down.sql
A	priv/migrations/00000369_cs_journal_widget_token_fence.up.sql
A	priv/migrations/00000370_cs_journal_widget_installation_fence.down.sql
A	priv/migrations/00000370_cs_journal_widget_installation_fence.up.sql
A	priv/migrations/00000371_cs_journal_widget_default_workspace.down.sql
A	priv/migrations/00000371_cs_journal_widget_default_workspace.up.sql
A	priv/migrations/00000372_cs_journal_widget_session_fence.down.sql
A	priv/migrations/00000372_cs_journal_widget_session_fence.up.sql
A	priv/migrations/00000373_cs_journal_message_position.down.sql
A	priv/migrations/00000373_cs_journal_message_position.up.sql
A	priv/migrations/00000374_c2g_member_admission_projection.down.sql
A	priv/migrations/00000374_c2g_member_admission_projection.up.sql
A	priv/migrations/00000377_organization_direct_conversation.down.sql
A	priv/migrations/00000377_organization_direct_conversation.up.sql
A	priv/migrations/00000380_enterprise_group_source_grant.down.sql
A	priv/migrations/00000380_enterprise_group_source_grant.up.sql
A	priv/migrations/00000383_enterprise_announcement_target_grant.down.sql
A	priv/migrations/00000383_enterprise_announcement_target_grant.up.sql
A	priv/migrations/00000385_organization_direct_conversation_message.down.sql
A	priv/migrations/00000385_organization_direct_conversation_message.up.sql
A	priv/migrations/00000387_enterprise_announcement_delivery.down.sql
A	priv/migrations/00000387_enterprise_announcement_delivery.up.sql
A	priv/migrations/00000388_enterprise_announcement_delivery_state.down.sql
A	priv/migrations/00000388_enterprise_announcement_delivery_state.up.sql
A	priv/migrations/00000389_department_admin_source.down.sql
A	priv/migrations/00000389_department_admin_source.up.sql
A	priv/migrations/00000390_enterprise_asset_integration_source.down.sql
A	priv/migrations/00000390_enterprise_asset_integration_source.up.sql
A	priv/migrations/00000391_enterprise_oa_login_integration_source.down.sql
A	priv/migrations/00000391_enterprise_oa_login_integration_source.up.sql
A	priv/migrations/00000392_enterprise_group_source_grant_retirement.down.sql
A	priv/migrations/00000392_enterprise_group_source_grant_retirement.up.sql
A	priv/migrations/00000393_enterprise_application_credential_retirement.down.sql
A	priv/migrations/00000393_enterprise_application_credential_retirement.up.sql
A	priv/migrations/00000394_enterprise_integration_access_key_root_retirement.down.sql
A	priv/migrations/00000394_enterprise_integration_access_key_root_retirement.up.sql
A	priv/migrations/00000395_enterprise_direct_guard_reapply.down.sql
A	priv/migrations/00000395_enterprise_direct_guard_reapply.up.sql
A	priv/migrations/00000396_retired_credential_catalog_comment_refresh.down.sql
A	priv/migrations/00000396_retired_credential_catalog_comment_refresh.up.sql
A	scripts/api_acceptance/aa_auth.py
A	scripts/api_acceptance/aa_bootstrap.py
A	scripts/api_acceptance/aa_discover.py
A	scripts/api_acceptance/aa_executor.py
A	scripts/api_acceptance/aa_gen_catalog.py
A	scripts/api_acceptance/aa_method_truth.py
A	scripts/api_acceptance/aa_report.py
A	scripts/api_acceptance/aa_round.sh
A	scripts/api_acceptance/aa_sanitize.py
A	scripts/api_acceptance/aa_xlsx.py
A	scripts/checks/check_resource_isolation.sh
A	scripts/checks/compliance/check_license_policy.py
A	scripts/checks/contracts/check_s2c_action_inventory.py
A	scripts/checks/contracts/contract_compat.py
A	scripts/checks/contracts/contract_impact.py
A	scripts/checks/contracts/generated_code_provenance.py
A	scripts/checks/contracts/verify_admin_contract_evidence.py
A	scripts/checks/docs/check_rule_rollout_ledger.py
A	scripts/checks/reliability/check_inventory.py
A	scripts/checks/reliability/check_wal_only_switches.py
A	scripts/checks/reliability/scan_s2c.escript
A	scripts/checks/repository/check_validation_entrypoints.py
A	scripts/ci/native-eunit-uid-preflight.py
A	scripts/lib/sync_pinned_deps.sh
A	scripts/release/journal_backup_manifest.escript
A	scripts/release/journal_machine_version.escript
A	scripts/release/journal_node_rekey.escript
A	scripts/release/validate_boot_config.escript
A	src/api/enterprise_announcement_delivery_handler.erl
A	src/api/enterprise_organization_announcement_handler.erl
A	src/api/enterprise_workspace_member_handler.erl
A	src/api/group_member_eligibility_handler.erl
A	src/api/msg_journal_cs_history_http.erl
A	src/api/organization_direct_conversation_handler.erl
A	src/api/organization_direct_conversation_history_handler.erl
A	src/api/organization_direct_conversation_message_action_handler.erl
A	src/ds/channel_admin_revision.erl
A	src/ds/enterprise_application_directory_revision.erl
A	src/ds/enterprise_binding_revision.erl
A	src/ds/enterprise_credential_revision.erl
A	src/ds/enterprise_source_revision.erl
A	src/ds/group_member_admission_ds.erl
A	src/ds/journal_revision_guard.erl
A	src/ds/message_conversation_envelope.erl
A	src/ds/moment_notice_revision.erl
A	src/ds/msg_journal_channel_cutover.erl
A	src/ds/msg_journal_channel_message_origin.erl
A	src/ds/msg_journal_cs_conversation_revision.erl
A	src/ds/msg_journal_enterprise_account_revision.erl
A	src/ds/msg_journal_enterprise_identity_revision.erl
A	src/ds/msg_journal_organization_lifecycle_revision.erl
A	src/ds/msg_journal_organization_member_revision.erl
A	src/ds/msg_journal_workspace_member_revision.erl
A	src/ds/organization_direct_conversation_access_ds.erl
A	src/ds/organization_direct_conversation_ds.erl
A	src/ds/organization_direct_conversation_lease_ds.erl
A	src/features/customer_service/application/session/cs_session_journal_app.erl
A	src/features/customer_service/infrastructure/cs_pg_session_read.erl
A	src/features/customer_service/interfaces/cs_http_error.erl
A	src/features/customer_service/interfaces/cs_platform_actions.erl
A	src/lib/attachment_storage/attachment_storage_boot.erl
A	src/lib/elib_pg_journal_role.erl
A	src/lib/imboy_boot_config.erl
A	src/lib/imboy_journal_boot.erl
A	src/lib/imboy_journal_rekey_guard.erl
A	src/lib/organization/application/organization_first_entry_app.erl
A	src/logic/attach_logic_scope_adapter.erl
A	src/logic/channel_journal_departure_logic.erl
A	src/logic/enterprise_announcement_delivery.erl
A	src/logic/enterprise_announcement_digest.erl
A	src/logic/enterprise_announcement_push_worker.erl
A	src/logic/enterprise_announcement_send_scope.erl
A	src/logic/enterprise_announcement_targets_admin_logic.erl
A	src/logic/enterprise_announcement_targets_input.erl
A	src/logic/enterprise_department_admin_read_logic.erl
A	src/logic/enterprise_group_admission.erl
A	src/logic/enterprise_group_input.erl
A	src/logic/enterprise_group_source_read_guard.erl
A	src/logic/enterprise_message_payload.erl
A	src/logic/enterprise_organization_announcement_access.erl
A	src/logic/enterprise_organization_announcement_read.erl
A	src/logic/enterprise_workspace_member_command.erl
A	src/logic/group_create_logic.erl
A	src/logic/group_journal_rejoin_logic.erl
A	src/logic/group_member_eligibility_logic.erl
A	src/logic/group_member_uids.erl
A	src/logic/group_parent_authority_logic.erl
A	src/logic/group_parent_authority_recovery.erl
A	src/logic/msg_c2c_journal_payload.erl
A	src/logic/msg_journal_c2c_cutover.erl
A	src/logic/msg_journal_c2g_cutover_logic.erl
A	src/logic/msg_journal_send_reply.erl
A	src/logic/organization_admin_governance_logic.erl
A	src/logic/organization_direct_conversation_audit.erl
A	src/logic/organization_direct_conversation_logic.erl
A	src/logic/organization_direct_conversation_message_logic.erl
A	src/logic/organization_journal_departure_logic.erl
A	src/logic/workspace_journal_departure_logic.erl
A	src/logic/workspace_journal_lifecycle.erl
A	src/msg_journal_bot_lease.erl
A	src/msg_journal_c2c_device_ack.erl
A	src/msg_journal_c2c_mutation_ingress.erl
A	src/msg_journal_c2c_offline.erl
A	src/msg_journal_c2g_action.erl
A	src/msg_journal_c2g_action_contract.erl
A	src/msg_journal_c2g_device_ack.erl
A	src/msg_journal_c2g_offline.erl
A	src/msg_journal_channel_edit_ingress.erl
A	src/msg_journal_channel_feed_replay.erl
A	src/msg_journal_channel_feed_writer.erl
A	src/msg_journal_channel_publish_ingress.erl
A	src/msg_journal_channel_removal_relay.erl
A	src/msg_journal_channel_revoke_ingress.erl
A	src/msg_journal_cs_accepted_event.erl
A	src/msg_journal_cs_activation_preflight.erl
A	src/msg_journal_cs_activation_stage.erl
A	src/msg_journal_cs_history_splice.erl
A	src/msg_journal_cs_http_route.erl
A	src/msg_journal_cs_materializer.erl
A	src/msg_journal_cs_seat_ack.erl
A	src/msg_journal_cs_seat_replay.erl
A	src/msg_journal_cs_send.erl
A	src/msg_journal_cs_send_authority.erl
A	src/msg_journal_cs_widget_authority.erl
A	src/msg_journal_cs_widget_replay.erl
A	src/msg_journal_cs_widget_send.erl
A	src/msg_journal_enterprise_credential.erl
A	src/msg_journal_enterprise_credential_reader.erl
A	src/msg_journal_enterprise_credential_warm.erl
A	src/msg_journal_enterprise_direct_intent.erl
A	src/msg_journal_enterprise_direct_resource.erl
A	src/msg_journal_enterprise_direct_send.erl
A	src/msg_journal_enterprise_external_receipt.erl
A	src/msg_journal_enterprise_idempotency.erl
A	src/msg_journal_enterprise_nonce.erl
A	src/msg_journal_enterprise_read_stage.erl
A	src/msg_journal_enterprise_receipt_import.erl
A	src/msg_journal_s2c_delete.erl
A	src/msg_journal_s2c_delete_offline.erl
A	src/msg_journal_s2c_device_ack.erl
A	src/msg_journal_s2c_notice.erl
A	src/msg_journal_s2c_reminder.erl
A	src/msg_s2c_delete_projection.erl
A	src/repo/cs_pg_journal_authority.erl
A	src/repo/cs_pg_journal_history.erl
A	src/repo/cs_pg_journal_legacy_inventory.erl
A	src/repo/cs_pg_journal_message_projection.erl
A	src/repo/cs_pg_journal_policy.erl
A	src/repo/cs_pg_journal_response_baseline.erl
A	src/repo/cs_pg_journal_seat_authority.erl
A	src/repo/cs_pg_journal_widget_default.erl
A	src/repo/cs_pg_journal_widget_installation.erl
A	src/repo/cs_pg_journal_widget_session.erl
A	src/repo/cs_pg_journal_widget_token.erl
A	src/repo/cs_pg_journal_workspace.erl
A	src/repo/enterprise_announcement_delivery_repo.erl
A	src/repo/enterprise_announcement_delivery_state_repo.erl
A	src/repo/enterprise_announcement_target_grant_repo.erl
A	src/repo/enterprise_announcement_target_scope_repo.erl
A	src/repo/enterprise_organization_announcement_repo.erl
A	src/repo/enterprise_receipt_snapshot_repo.erl
A	src/repo/enterprise_receipt_transaction_repo.erl
A	src/repo/group_parent_authority_intent_repo.erl
A	src/repo/group_rejoin_intent_repo.erl
A	src/repo/journal_cs_parent_repo.erl
A	src/repo/journal_revision_repo.erl
A	src/repo/msg_archive_c2g_repo.erl
A	src/repo/msg_journal_c2c_device_receipt.erl
A	src/repo/msg_journal_c2g_action_projection.erl
A	src/repo/msg_journal_c2g_device_receipt.erl
A	src/repo/msg_journal_c2g_member_admission_repo.erl
A	src/repo/msg_journal_channel_projection.erl
A	src/repo/msg_journal_cs_device_ack_projection.erl
A	src/repo/msg_journal_cs_projection.erl
A	src/repo/msg_journal_s2c_delete_projection.erl
A	src/repo/msg_journal_s2c_device_receipt.erl
A	src/repo/msg_journal_s2c_notice_projection.erl
A	src/repo/msg_s2c_delete_repo.erl
A	src/repo/msg_store_remind_staging_repo.erl
A	src/repo/organization_direct_conversation_repo.erl
A	src/repo/organization_journal_departure_repo.erl
A	src/repo/workspace_journal_departure_repo.erl
A	test/acceptance/delivery/pg30acc/bootstrap_stack.sh
A	test/acceptance/delivery/pg30acc/build_window_a_receipt.py
A	test/acceptance/delivery/pg30acc/journal_restart.escript
A	test/acceptance/delivery/pg30acc/l2_survival_diag.py
A	test/acceptance/delivery/pg30acc/lease_wall_diag.py
A	test/acceptance/delivery/pg30acc/lease_wall_rpc.escript
A	test/acceptance/delivery/pg30acc/legacy_offline_pull_probe.py
A	test/acceptance/delivery/pg30acc/mint_token.escript
A	test/acceptance/delivery/pg30acc/run_lease_wall_diag.sh
A	test/acceptance/delivery/pg30acc/run_window_a.sh
A	test/acceptance/delivery/pg30acc/run_window_bc.sh
A	test/acceptance/delivery/pg30acc/shared_token_diag.py
A	test/acceptance/delivery/pg30acc/webhook_outage_probe.py
A	test/acceptance/delivery/pg30acc/ws_load.py
A	test/acceptance/delivery/pg30v52/README.md
A	test/acceptance/delivery/pg30v52/fixture_seed.sql
A	test/acceptance/delivery/pg30v52/pg30v52_admission.py
A	test/acceptance/delivery/pg30v52/pg30v52_controller.py
A	test/acceptance/delivery/pg30v52/pg30v52_journal_probe.escript
A	test/acceptance/delivery/pg30v52/pg30v52_loopback_tls.py
A	test/acceptance/delivery/pg30v52/pg30v52_reconcile.py
A	test/acceptance/delivery/pg30v52/pg30v52_rtc_sidecar.py
A	test/acceptance/delivery/pg30v52/rtc_fixture_seed.sql
A	test/acceptance/delivery/pg30v52/run_negative_controls.sh
A	test/acceptance/delivery/pg30v52/run_short_rehearsal.sh
A	test/acceptance/delivery/pg30v52/s7_lm_chat_probe.py
A	test/acceptance/delivery/pg30v52/s7_rtc_probe.py
A	test/acceptance/delivery/pg30v52/s7_schedule_remind_probe.py
A	test/acceptance/delivery/pg30v52/send_matrix.json
A	test/acceptance/delivery/s2c/README.md
A	test/acceptance/delivery/s2c/cross/fixture.sql
A	test/acceptance/delivery/s2c/cross/run.sh
A	test/acceptance/delivery/s2c/cross/s2c_backend_ra_checks.erl
A	test/acceptance/delivery/s2c/device/run.sh
A	test/acceptance/delivery/s2c/device/s2c_device_pg_tests.erl
A	test/acceptance/delivery/s2c/run-pg.sh
A	test/acceptance/delivery/s2c/s2c_observed_apply_test.dart
A	test/acceptance/delivery/s2c/s2c_pg30.py
A	test/acceptance/delivery/s2c/scenario_a_device_legs.py
A	test/acceptance/delivery/s2c/scenario_a_reconcile.py
A	test/adm/adm_enterprise_integration_handler_tests.erl
A	test/adm/adm_group_schedule_restore_tests.erl
A	test/api/be06_authorization_negative_matrix_tests.erl
A	test/api/c2c_mutation_offline_tests.erl
A	test/api/channel_handler_unavailable_tests.erl
A	test/api/enterprise_announcement_channel_http_pg_tests.erl
A	test/api/enterprise_announcement_delivery_http_pg_tests.erl
A	test/api/enterprise_announcement_delivery_param_http_tests.erl
A	test/api/enterprise_announcement_group_http_pg_tests.erl
A	test/api/enterprise_announcement_offline_http_pg_tests.erl
A	test/api/enterprise_application_credential_retirement_pg_tests.erl
A	test/api/enterprise_department_admin_param_http_tests.erl
A	test/api/enterprise_department_admin_pg_tests.erl
A	test/api/enterprise_group_source_read_pg_tests.erl
A	test/api/enterprise_integration_key_lifecycle_pg_tests.erl
A	test/api/enterprise_integration_key_root_retirement_pg_tests.erl
A	test/api/enterprise_internal_journal_upgrade_pg_tests.erl
A	test/api/enterprise_organization_announcement_http_pg_tests.erl
A	test/api/enterprise_signed_authority_tests.erl
A	test/api/enterprise_system_group_admission_http_pg_tests.erl
A	test/api/enterprise_webhook_system_isolation_http_tests.erl
A	test/api/enterprise_workspace_governance_param_http_tests.erl
A	test/api/friend_delete_refused_tests.erl
A	test/api/group_member_alias_wal_tests.erl
A	test/api/group_member_eligibility_handler_tests.erl
A	test/api/group_member_eligibility_http_pg_tests.erl
A	test/api/group_member_leave_wal_tests.erl
A	test/api/legacy_app_credential_fixture.erl
A	test/api/msg_journal_channel_revoke_http_tests.erl
A	test/api/organization_default_workspace_http_pg_tests.erl
A	test/api/organization_direct_conversation_history_http_pg_tests.erl
A	test/api/organization_direct_conversation_http_pg_tests.erl
A	test/api/organization_direct_conversation_message_action_http_pg_tests.erl
A	test/api/organization_direct_conversation_read_http_pg_tests.erl
A	test/api/organization_member_audit_http_pg_tests.erl
A	test/api/s2c_ack_device_tests.erl
A	test/api/s2c_presence_action_tests.erl
A	test/api/user_device_revocation_dispatch_tests.erl
A	test/api/websocket_ping_renewal_tests.erl
A	test/common/eunit_nonempty_guard.erl
A	test/common/eunit_throttle_config_tests.erl
A	test/common/test_pg_guard.erl
A	test/common/wal_eunit_support.erl
A	test/common/wal_eunit_support_lifecycle_tests.erl
A	test/ds/channel_admin_notice_tests.erl
A	test/ds/channel_admin_revision_tests.erl
A	test/ds/channel_deleted_wal_tests.erl
A	test/ds/cs_pg_journal_authority_tests.erl
A	test/ds/cs_pg_journal_legacy_inventory_tests.erl
A	test/ds/cs_pg_journal_policy_tests.erl
A	test/ds/cs_pg_journal_response_baseline_tests.erl
A	test/ds/cs_pg_journal_seat_authority_tests.erl
A	test/ds/cs_pg_journal_workspace_tests.erl
A	test/ds/group_member_admission_pg_tests.erl
A	test/ds/group_schedule_ds_tests.erl
A	test/ds/moment_notice_revision_tests.erl
A	test/ds/msg_journal_channel_cutover_tests.erl
A	test/ds/msg_journal_channel_message_origin_tests.erl
A	test/ds/msg_journal_cs_conversation_revision_tests.erl
A	test/ds/msg_journal_cs_history_http_tests.erl
A	test/ds/msg_journal_cs_history_splice_tests.erl
A	test/ds/msg_journal_cs_materializer_tests.erl
A	test/ds/msg_journal_cs_seat_ack_tests.erl
A	test/ds/msg_journal_cs_seat_replay_tests.erl
A	test/ds/msg_journal_cs_send_tests.erl
A	test/ds/msg_journal_cs_widget_replay_tests.erl
A	test/ds/msg_journal_organization_member_revision_tests.erl
A	test/ds/msg_s2c_delete_pg_checks.erl
A	test/ds/organization_direct_conversation_access_pg_tests.erl
A	test/ds/organization_direct_conversation_envelope_tests.erl
A	test/ds/organization_direct_conversation_isolation_pg_tests.erl
A	test/ds/organization_direct_conversation_migration_pg_tests.erl
A	test/features/customer_service/infrastructure/cs_pg_journal_message_projection_tests.erl
A	test/features/customer_service/infrastructure/cs_pg_journal_read_projection_tests.erl
A	test/features/enterprise_business/application/asset/eb_asset_stub_confirmation.erl
A	test/features/enterprise_business/infrastructure/eb_pg_canonical_material_tests.erl
A	test/features/enterprise_business/infrastructure/eb_pg_canonical_projection_pg_tests.erl
A	test/features/enterprise_business/infrastructure/eb_pg_delivery_ack_fence_pg_tests.erl
A	test/features/enterprise_business/infrastructure/eb_pg_delivery_ack_projection_tests.erl
A	test/features/enterprise_business/interfaces/eb_direct_test_support.erl
A	test/fixtures/contract_compat/db_enum_additive/new/.contract/api_contract.json
A	test/fixtures/contract_compat/db_enum_additive/old/.contract/api_contract.json
A	test/fixtures/contract_compat/db_enum_value_removal/new/.contract/api_contract.json
A	test/fixtures/contract_compat/db_enum_value_removal/old/.contract/api_contract.json
A	test/fixtures/contract_compat/error_codes_additive/new/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_additive/old/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_comment_only/new/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_comment_only/old/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_removal/new/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_removal/old/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_renumber/new/include/error_code.hrl
A	test/fixtures/contract_compat/error_codes_renumber/old/include/error_code.hrl
A	test/fixtures/contract_compat/manifest.json
A	test/fixtures/contract_compat/proto_additive/new/src/imboy.proto
A	test/fixtures/contract_compat/proto_additive/old/src/imboy.proto
A	test/fixtures/contract_compat/proto_field_removal/new/src/imboy.proto
A	test/fixtures/contract_compat/proto_field_removal/old/src/imboy.proto
A	test/fixtures/contract_compat/proto_renumber/new/src/imboy.proto
A	test/fixtures/contract_compat/proto_renumber/old/src/imboy.proto
A	test/fixtures/contract_compat/rest_endpoints_additive/new/.contract/api_contract.json
A	test/fixtures/contract_compat/rest_endpoints_additive/old/.contract/api_contract.json
A	test/fixtures/contract_compat/rest_endpoints_handler_change/new/.contract/api_contract.json
A	test/fixtures/contract_compat/rest_endpoints_handler_change/old/.contract/api_contract.json
A	test/fixtures/contract_compat/rest_endpoints_removal/new/.contract/api_contract.json
A	test/fixtures/contract_compat/rest_endpoints_removal/old/.contract/api_contract.json
A	test/fixtures/contract_compat/ws_actions_additive/new/.contract/api_contract.json
A	test/fixtures/contract_compat/ws_actions_additive/old/.contract/api_contract.json
A	test/fixtures/contract_compat/ws_actions_handler_change/new/.contract/api_contract.json
A	test/fixtures/contract_compat/ws_actions_handler_change/old/.contract/api_contract.json
A	test/fixtures/generated_code_provenance/mutated-duplicate-output.yml
A	test/fixtures/generated_code_provenance/mutated-unknown-key.yml
A	test/fixtures/generated_code_provenance/mutated-vendor-without-emergency.yml
A	test/fixtures/generated_code_provenance/valid-mini.yml
A	test/fixtures/license_policy/baseline-valid.yml
A	test/fixtures/license_policy/inventory-clean.tsv
A	test/fixtures/license_policy/inventory-negative.tsv
A	test/fixtures/license_policy/policy-valid.yml
A	test/journal_fence_fake.erl
A	test/lib/be01_sup_child_fixture.erl
A	test/lib/be01_supervision_lifecycle_tests.erl
A	test/lib/be01_supervision_shutdown_tests.erl
A	test/lib/imboy_journal_rekey_guard_tests.erl
A	test/lib/imboy_rate_limit_tests.erl
A	test/lib/organization/organization_first_entry_pg_tests.erl
A	test/lib/test_pg_guard_tests.erl
A	test/logic/attach_logic_org_dm_tests.erl
A	test/logic/enterprise_a2_contract_tests.erl
A	test/logic/enterprise_announcement_digest_tests.erl
A	test/logic/enterprise_announcement_push_payload_tests.erl
A	test/logic/enterprise_announcement_targets_input_tests.erl
A	test/logic/enterprise_application_directory_revision_tests.erl
A	test/logic/enterprise_binding_revision_tests.erl
A	test/logic/enterprise_credential_revision_tests.erl
A	test/logic/enterprise_directory_export_surface_tests.erl
A	test/logic/enterprise_full_api_static_tests.erl
A	test/logic/enterprise_source_revision_tests.erl
A	test/logic/enterprise_workspace_member_command_tests.erl
A	test/logic/enterprise_workspace_member_receipt_pg_tests.erl
A	test/logic/group_member_admission_tests.erl
A	test/logic/group_member_eligibility_logic_tests.erl
A	test/logic/group_member_journal_admission_e2e_tests.erl
A	test/logic/group_parent_authority_logic_tests.erl
A	test/logic/msg_c2s_entrypoint_guard_tests.erl
A	test/logic/msg_journal_c2c_activation_tests.erl
A	test/logic/msg_journal_c2g_cutover_logic_tests.erl
A	test/logic/msg_journal_c2g_routing_tests.erl
A	test/logic/msg_journal_s2c_admission_tests.erl
A	test/logic/msg_s2c_delete_fault_tests.erl
A	test/logic/organization_direct_conversation_delivery_tests.erl
A	test/logic/organization_direct_conversation_event_tests.erl
A	test/logic/organization_direct_conversation_lease_pg_tests.erl
A	test/logic/organization_direct_conversation_lease_tests.erl
A	test/logic/organization_direct_conversation_message_tests.erl
A	test/logic/organization_direct_conversation_olm_claim_tests.erl
A	test/logic/organization_direct_forward_guard_tests.erl
A	test/logic/s2c_control_policy_tests.erl
A	test/logic/workspace_departure_hook_pg_tests.erl
A	test/logic/workspace_journal_departure_hook_tests.erl
A	test/logic/workspace_journal_departure_logic_tests.erl
A	test/msg_journal_c2c_guarded_projection_tests.erl
A	test/msg_journal_c2c_mutation_ingress_tests.erl
A	test/msg_journal_c2c_offline_tests.erl
A	test/msg_journal_c2g_action_contract_tests.erl
A	test/msg_journal_c2g_action_delivery_tests.erl
A	test/msg_journal_c2g_action_projection_tests.erl
A	test/msg_journal_c2g_action_tests.erl
A	test/msg_journal_c2g_device_ack_tests.erl
A	test/msg_journal_c2g_offline_tests.erl
A	test/msg_journal_channel_feed_writer_tests.erl
A	test/msg_journal_channel_publish_ingress_tests.erl
A	test/msg_journal_channel_removal_relay_tests.erl
A	test/msg_journal_enterprise_credential_tests.erl
A	test/msg_journal_enterprise_direct_intent_tests.erl
A	test/msg_journal_enterprise_external_receipt_tests.erl
A	test/msg_journal_enterprise_idempotency_tests.erl
A	test/msg_journal_enterprise_nonce_tests.erl
A	test/msg_journal_enterprise_receipt_import_tests.erl
A	test/msg_journal_s2c_delete_tests.erl
A	test/repo/enterprise_announcement_delivery_repo_pg_tests.erl
A	test/repo/enterprise_announcement_target_scope_repo_pg_tests.erl
A	test/repo/enterprise_internal_signature_repo_tests.erl
A	test/repo/enterprise_receipt_snapshot_repo_tests.erl
A	test/repo/enterprise_receipt_transaction_repo_tests.erl
A	test/repo/msg_journal_c2c_projector_callback_tests.erl
A	test/repo/msg_journal_channel_projection_tests.erl
A	test/repo/msg_journal_cs_device_ack_projection_tests.erl
A	test/repo/msg_journal_cs_projection_tests.erl
A	test/repo/msg_journal_s2c_notice_projection_tests.erl
A	test/repo/organization_direct_conversation_audit_pg_tests.erl
A	test/repo/organization_direct_conversation_message_action_pg_tests.erl
A	test/repo/organization_direct_conversation_read_pg_tests.erl
A	test/repo/organization_directory_departure_pg_tests.erl
A	test/repo/user_repo_fence_pg_tests.erl
A	test/scripts/imboy/journal_upgrade_backup_test.sh
A	test/scripts/imboy/license_inventory_tsv_test.sh
A	test/scripts/imboy/test_check_license_policy.py
A	test/scripts/imboy/test_check_validation_entrypoints.py
A	test/scripts/imboy/test_contract_compat.py
A	test/scripts/imboy/test_contract_impact.py
A	test/scripts/imboy/test_generated_code_provenance.py
A	test/scripts/imboy/test_verify_admin_contract_evidence.py
A	test/scripts/native_eunit_env_test.py
A	test/scripts/test_pg30v52_controller.py
A	test/scripts/test_pg30v52_loopback_tls.py
A	test/scripts/test_pg30v52_rtc_sidecar.py
A	test/scripts/test_s2c_action_inventory.py
A	test/scripts/test_s2c_pg30.py
A	test/scripts/test_wal_only_switches.py
```

### 修改（871）

```text
M	.contract/api_contract.json
M	.github/workflows/backend-ci.yml
M	.github/workflows/backend-runtime.yml
M	.github/workflows/contract-gate.yml
M	.github/workflows/native-shell-delivery.yml
M	.github/workflows/quality.yml
M	.github/workflows/security-scan.yml
M	.gitignore
M	.gitleaks.toml
M	.qa/elvis-baseline.tsv
M	.qa/nightly-gate.sh
M	Makefile
M	RELEASES.md
M	api/flatten_internal.py
M	api/internal/v1/CHANGELOG.md
M	api/internal/v1/IMBoy-Internal-API-v1.postman_collection.json
M	api/internal/v1/POSTMAN_COLLECTION_GUIDE.md
M	api/internal/v1/POSTMAN_COLLECTION_QA.md
M	api/internal/v1/README.md
M	api/internal/v1/endpoints.md
M	api/internal/v1/manifest.yaml
M	api/openapi-adm.yaml
M	api/openapi-api.yaml
M	api/openapi-internal.bundle.yaml
M	api/openapi-internal.yaml
M	api/openapi.yaml
M	api/paths/api/v1/msg/offline.yaml
M	api/paths/internal/v1/application/self.yaml
M	api/paths/internal/v1/channel/detail.yaml
M	api/paths/internal/v1/channel/list.yaml
M	api/paths/internal/v1/channel/messages.yaml
M	api/paths/internal/v1/conversation/notifications.yaml
M	api/paths/internal/v1/customer-service/seat.yaml
M	api/paths/internal/v1/customer-service/seats.yaml
M	api/paths/internal/v1/directory/departments.yaml
M	api/paths/internal/v1/directory/memberships.yaml
M	api/paths/internal/v1/directory/organizations.yaml
M	api/paths/internal/v1/directory/persons.yaml
M	api/paths/internal/v1/directory/provision.yaml
M	api/paths/internal/v1/directory/sync.yaml
M	api/paths/internal/v1/directory/users.yaml
M	api/paths/internal/v1/file/confirm.yaml
M	api/paths/internal/v1/file/governance.yaml
M	api/paths/internal/v1/file/presign.yaml
M	api/paths/internal/v1/friend-request/create.yaml
M	api/paths/internal/v1/group/create.yaml
M	api/paths/internal/v1/group/detail.yaml
M	api/paths/internal/v1/group/member-roles.yaml
M	api/paths/internal/v1/group/members.yaml
M	api/paths/internal/v1/group/messages.yaml
M	api/paths/internal/v1/identity/directory.yaml
M	api/paths/internal/v1/identity/mappings.yaml
M	api/paths/internal/v1/identity/resolve.yaml
M	api/paths/internal/v1/integration/bindings.yaml
M	api/paths/internal/v1/integration/webhook-deliveries.yaml
M	api/paths/internal/v1/integration/webhook-replay.yaml
M	api/paths/internal/v1/integration/webhook-test-delivery.yaml
M	api/paths/internal/v1/integration/webhook.yaml
M	api/paths/internal/v1/message/direct.yaml
M	api/paths/internal/v1/oa-login/tickets.yaml
M	api/paths/internal/v1/oa-sso/exchange.yaml
M	api/paths/internal/v1/project/detail.yaml
M	api/paths/internal/v1/project/list.yaml
M	api/paths/internal/v1/sso/login-tickets.yaml
M	api/paths/internal/v1/webhook/configure.yaml
M	api/paths/internal/v1/webhook/deliveries.yaml
M	api/paths/internal/v1/webhook/replay.yaml
M	api/paths/internal/v1/webhook/test-delivery.yaml
M	api/paths/internal/v1/workspace/detail.yaml
M	api/paths/internal/v1/workspace/list.yaml
M	config/sys.config.example
M	deploy/helm/templates/deployment-backend.yaml
M	deploy/helm/values.yaml
M	deploy/native-shell/CHECKSUMS.sha256
M	deploy/native-shell/lib/common.sh
M	deploy/native-shell/lib/render.sh
M	deploy/native-shell/lib/services.sh
M	deploy/native-shell/metadata/release.env
M	deploy/native-shell/tests/run.sh
M	deploy/native-shell/tools/build-backend.sh
M	deploy/native-shell/tools/build-native-dependencies.sh
M	deploy/native-shell/tools/prepare-payload.sh
M	deploy/native-shell/tools/test-payload-tools.sh
M	deploy/nginx/prod-vhosts/web.imboy.pub.conf
M	deploy/preflight.sh
M	dialyzer.baseline
M	docker-compose.yml
M	docker/README.md
M	docker/pg18_Dockerfile
M	docker/test_build_images.py
M	docs/README.md
M	docs/architecture/2026-09-21-epgz05-oa-sso-contract.md
M	docs/architecture/journal-c2c-lease-prefetch.md
M	docs/compliance/data-disposition.yml
M	docs/engineering/engineering-guardrails.md
M	docs/engineering/pg30-status.json
M	docs/guides/bot-developer-guide.md
M	docs/guides/oa-sso-integration-guide.md
M	docs/guides/operations/deployment/compose-operations.md
M	docs/guides/operations/deployment/deploy-script.md
M	docs/guides/operations/deployment/local-quickstart.md
M	docs/guides/operations/deployment/native-shell/MANUAL.zh-CN.md
M	docs/guides/operations/postgres-read-replica.md
M	docs/prompts/ECC_USE_CASES.zh-CN.md
M	docs/reference/contracts/repository-artifacts.json
M	docs/reference/e2ee-security-boundary.md
M	docs/reference/engineering/baseline-change-records.yml
M	docs/reference/engineering/message-reliability-contract.md
M	docs/reference/engineering/message-reliability-contracts.yml
M	docs/reference/engineering/rule-governance.md
M	docs/reference/engineering/rule-registry.yml
M	docs/reference/make-commands.md
M	docs/reference/rest-api-v1-catalog.md
M	docs/reference/ws-protocol-contract.md
M	include/cache.hrl
M	include/common.hrl
M	include/deps.mk
M	include/group_role.hrl
M	include/imboy_const.hrl
M	include/imboy_frame.hrl
M	include/imboy_plugin.hrl
M	include/log.hrl
M	include/quality.mk
M	priv/migrations/00000013_attachment_scope.up.sql
M	priv/migrations/00000136_enterprise_internal_foundation.up.sql
M	priv/migrations/00000214_talk_record_job_t12.up.sql
M	priv/migrations/00000298_enterprise_integration_access_key.up.sql
M	priv/migrations/00000299_enterprise_integration_org_binding.down.sql
M	priv/migrations/00000300_internal_nonce_credential_domain.down.sql
M	priv/migrations/00000300_internal_nonce_credential_domain.up.sql
M	priv/migrations/00000301_internal_idempotency_source_scope.up.sql
M	relx.config
M	scripts/.env.deploy.example
M	scripts/archive/phase1-w14/phase1_w14_delivery_check.sh
M	scripts/check_scripts_registry.py
M	scripts/checks/check_intapi_param_coverage.py
M	scripts/checks/contracts/gen_intapi_case_catalog.py
M	scripts/checks/docs/check_governance_controls.py
M	scripts/checks/docs/check_message_reliability_contracts.py
M	scripts/checks/docs/check_rule_registry.py
M	scripts/checks/features/generate_product_features.py
M	scripts/checks/features/verify_product_feature_artifacts.py
M	scripts/checks/file_size_ratchet.py
M	scripts/ci/core-eunit.sh
M	scripts/ci/native-eunit-bootstrap.sh
M	scripts/ci/native-eunit-pins.json
M	scripts/ci/native-eunit-run.sh
M	scripts/ci/native-eunit-uid-proof.py
M	scripts/ci/native_eunit_uid_preflight.erl
M	scripts/ci/test_native_uid_reporter.py
M	scripts/dev/seeds/seed_default_oa_application.escript
M	scripts/imboy-deploy.sh
M	scripts/imboy_ctl
M	scripts/lib/blue_green_deploy.sh
M	scripts/lib/check_prod_config.sh
M	scripts/lib/prepare_release_build.sh
M	scripts/lib/web_deploy.sh
M	scripts/ops/migration/drill_migrate.escript
M	scripts/quality.escript
M	scripts/registry/INVENTORY.yml
M	scripts/release/compliance/license_inventory.sh
M	scripts/release/drills/full07_runbook_drill.escript
M	scripts/release/validation/check_enterprise_release_manifest.py
M	src/adm/adm_ai_agent_handler.erl
M	src/adm/adm_app_version_handler.erl
M	src/adm/adm_bot_handler.erl
M	src/adm/adm_enterprise_application_handler.erl
M	src/adm/adm_enterprise_directory_handler.erl
M	src/adm/adm_enterprise_integration_handler.erl
M	src/adm/adm_enterprise_owner_claim_handler.erl
M	src/adm/adm_group_handler.erl
M	src/adm/adm_user_handler.erl
M	src/api/app_manifest_handler.erl
M	src/api/auth_middleware_api_v1.erl
M	src/api/bot_handler.erl
M	src/api/channel_handler.erl
M	src/api/channel_handler_message.erl
M	src/api/channel_webhook_handler.erl
M	src/api/enterprise_application_handler.erl
M	src/api/enterprise_directory_handler.erl
M	src/api/enterprise_directory_member_handler.erl
M	src/api/enterprise_friend_request_handler.erl
M	src/api/enterprise_group_handler.erl
M	src/api/enterprise_internal_audit_policy.erl
M	src/api/enterprise_internal_middleware.erl
M	src/api/enterprise_internal_rate.erl
M	src/api/enterprise_internal_read_page.erl
M	src/api/enterprise_internal_request.erl
M	src/api/enterprise_internal_routes.erl
M	src/api/enterprise_internal_signature.erl
M	src/api/enterprise_internal_write_handler.erl
M	src/api/enterprise_message_handler.erl
M	src/api/enterprise_sso_issue_handler.erl
M	src/api/enterprise_webhook_handler.erl
M	src/api/enterprise_webhook_system_handler.erl
M	src/api/enterprise_workspace_handler.erl
M	src/api/feature_gate_middleware.erl
M	src/api/feedback_handler.erl
M	src/api/friend_category_handler.erl
M	src/api/friend_handler.erl
M	src/api/group_handler.erl
M	src/api/group_member_handler.erl
M	src/api/group_notice_handler.erl
M	src/api/group_schedule_handler.erl
M	src/api/group_vote_handler.erl
M	src/api/healthz_handler.erl
M	src/api/metrics_handler.erl
M	src/api/msg_handler.erl
M	src/api/rtc_room_handler.erl
M	src/api/throttle_middleware.erl
M	src/api/user_denylist_handler.erl
M	src/api/user_device_handler.erl
M	src/api/user_handler.erl
M	src/api/websocket_handler.erl
M	src/domain/enterprise_source_scope.erl
M	src/ds/attachment_ds.erl
M	src/ds/auth_ds.erl
M	src/ds/channel_admin_ds.erl
M	src/ds/channel_ds.erl
M	src/ds/channel_invitation_ds.erl
M	src/ds/channel_message_ds.erl
M	src/ds/channel_order_ds.erl
M	src/ds/channel_subscription_ds.erl
M	src/ds/channel_webhook_ds.erl
M	src/ds/config_ds.erl
M	src/ds/friend_category_ds.erl
M	src/ds/friend_ds.erl
M	src/ds/group_ds.erl
M	src/ds/group_member_ds.erl
M	src/ds/group_notice_ds.erl
M	src/ds/group_schedule_ds.erl
M	src/ds/message_ds.erl
M	src/ds/micro_community_access_ds.erl
M	src/ds/moment_ds.erl
M	src/ds/msg_c2c_ds.erl
M	src/ds/msg_operation_ds.erl
M	src/ds/msg_s2c_ds.erl
M	src/ds/msg_store_ds.erl
M	src/ds/msg_store_worker.erl
M	src/ds/push_notification_ds.erl
M	src/ds/user_denylist_ds.erl
M	src/ds/user_ds.erl
M	src/ds/websocket_ds.erl
M	src/ds/workspace_ds.erl
M	src/features/customer_service/application/cs_ports.erl
M	src/features/customer_service/application/cs_store_port.erl
M	src/features/customer_service/application/seat/cs_seat_governance_app.erl
M	src/features/customer_service/application/widget/cs_widget_session_app.erl
M	src/features/customer_service/customer_service_facade.erl
M	src/features/customer_service/domain/cs_presence.erl
M	src/features/customer_service/infrastructure/cs_pg_seat.erl
M	src/features/customer_service/infrastructure/cs_pg_seat_governance.erl
M	src/features/customer_service/infrastructure/cs_pg_session.erl
M	src/features/customer_service/infrastructure/cs_pg_store.erl
M	src/features/customer_service/infrastructure/cs_pg_token.erl
M	src/features/customer_service/infrastructure/cs_pg_widget.erl
M	src/features/customer_service/interfaces/cs_actions.erl
M	src/features/customer_service/interfaces/cs_http.erl
M	src/features/enterprise_business/application/contact/eb_contact_app.erl
M	src/features/enterprise_business/application/eb_ports.erl
M	src/features/enterprise_business/application/eb_store_port.erl
M	src/features/enterprise_business/application/retention/eb_retention_app.erl
M	src/features/enterprise_business/enterprise_business_facade.erl
M	src/features/enterprise_business/infrastructure/eb_pg_audit.erl
M	src/features/enterprise_business/infrastructure/eb_pg_canonical_tx.erl
M	src/features/enterprise_business/infrastructure/eb_pg_store.erl
M	src/features/enterprise_business/infrastructure/eb_pg_store_sql.erl
M	src/features/enterprise_business/interfaces/eb_enterprise_actions.erl
M	src/features/enterprise_business/interfaces/eb_enterprise_http.erl
M	src/features/enterprise_business/interfaces/eb_tenant_handler.erl
M	src/imboy_app.erl
M	src/imboy_pb.erl
M	src/imboy_router.erl
M	src/imboy_sup.erl
M	src/lib/attachment_storage/attachment_storage.erl
M	src/lib/attachment_storage/attachment_upload_spool.erl
M	src/lib/attachment_worker_port.erl
M	src/lib/bot_webhook_guard.erl
M	src/lib/elib_cnv.erl
M	src/lib/elib_oss.erl
M	src/lib/elib_param.erl
M	src/lib/elib_pg.erl
M	src/lib/elib_pg_deadline.erl
M	src/lib/elib_req.erl
M	src/lib/elib_str.erl
M	src/lib/elib_tsid_inventory.erl
M	src/lib/imboy_cache_policy.erl
M	src/lib/imboy_cache_sync_recover.erl
M	src/lib/imboy_codec.erl
M	src/lib/imboy_dependency_guard.erl
M	src/lib/imboy_env.erl
M	src/lib/imboy_message_helper.erl
M	src/lib/imboy_migrate.erl
M	src/lib/imboy_pg_connection.erl
M	src/lib/imboy_plugin.erl
M	src/lib/imboy_policy.erl
M	src/lib/imboy_policy_persistence.erl
M	src/lib/imboy_rate_limit.erl
M	src/lib/imboy_secret_policy.erl
M	src/lib/imboy_syn.erl
M	src/lib/imboy_telemetry.erl
M	src/lib/imboy_ws_action_registry.erl
M	src/lib/log_redact.erl
M	src/lib/organization/application/organization_default_workspace_app.erl
M	src/lib/organization/application/organization_department_app.erl
M	src/lib/organization/application/organization_invitation_app.erl
M	src/lib/organization/application/organization_invite_code_app.erl
M	src/lib/organization/application/organization_join_orchestrator.erl
M	src/lib/organization/application/organization_lifecycle.erl
M	src/lib/organization/application/organization_workspace_access.erl
M	src/lib/organization/domain/organization_default_workspace.erl
M	src/lib/organization/infrastructure/organization_default_workspace_pg.erl
M	src/lib/organization/infrastructure/organization_department_pg.erl
M	src/lib/organization/infrastructure/organization_invitation_pg.erl
M	src/lib/organization/interfaces/organization_api_handler.erl
M	src/lib/user_deletion_executor.erl
M	src/logic/adm_moderation_logic.erl
M	src/logic/agent_task_observer.erl
M	src/logic/ai_agent_group_reply.erl
M	src/logic/ai_agent_proactive.erl
M	src/logic/ai_agent_reply.erl
M	src/logic/ai_agent_runtime.erl
M	src/logic/attach_direct_logic.erl
M	src/logic/attach_logic.erl
M	src/logic/bot_logic.erl
M	src/logic/channel_logic_invitation.erl
M	src/logic/channel_logic_message.erl
M	src/logic/channel_logic_notify.erl
M	src/logic/channel_logic_order.erl
M	src/logic/channel_logic_subscription.erl
M	src/logic/channel_webhook_logic.erl
M	src/logic/enterprise_admin_governance_logic.erl
M	src/logic/enterprise_asset_logic.erl
M	src/logic/enterprise_asset_retention_logic.erl
M	src/logic/enterprise_channel_message_logic.erl
M	src/logic/enterprise_channel_write_logic.erl
M	src/logic/enterprise_cs_seat_logic.erl
M	src/logic/enterprise_directory_logic.erl
M	src/logic/enterprise_directory_member_logic.erl
M	src/logic/enterprise_directory_source_config_logic.erl
M	src/logic/enterprise_directory_sync_logic.erl
M	src/logic/enterprise_friend_request_logic.erl
M	src/logic/enterprise_group_logic.erl
M	src/logic/enterprise_identity_logic.erl
M	src/logic/enterprise_integration_binding_logic.erl
M	src/logic/enterprise_integration_ops.erl
M	src/logic/enterprise_internal_auth.erl
M	src/logic/enterprise_internal_boundary.erl
M	src/logic/enterprise_internal_idempotency.erl
M	src/logic/enterprise_internal_ops.erl
M	src/logic/enterprise_message_logic.erl
M	src/logic/enterprise_oa_login_logic.erl
M	src/logic/enterprise_oa_sso_logic.erl
M	src/logic/enterprise_owner_claim_logic.erl
M	src/logic/enterprise_security_monitor.erl
M	src/logic/enterprise_sso_logic.erl
M	src/logic/enterprise_webhook_logic.erl
M	src/logic/enterprise_workspace_logic.erl
M	src/logic/enterprise_workspace_write_logic.erl
M	src/logic/friend_logic.erl
M	src/logic/group_invite_logic.erl
M	src/logic/group_logic.erl
M	src/logic/group_member_logic.erl
M	src/logic/group_notice_logic.erl
M	src/logic/group_schedule_logic.erl
M	src/logic/group_task_logic.erl
M	src/logic/group_vote_logic.erl
M	src/logic/mention_logic.erl
M	src/logic/message_router_logic.erl
M	src/logic/messaging_logic.erl
M	src/logic/moderation_action_logic.erl
M	src/logic/moderation_policy.erl
M	src/logic/moment_logic.erl
M	src/logic/moment_logic_notify.erl
M	src/logic/msg_c2c_logic.erl
M	src/logic/msg_c2g_logic.erl
M	src/logic/msg_c2s_logic.erl
M	src/logic/msg_forward_logic.erl
M	src/logic/msg_rate_logic.erl
M	src/logic/msg_reaction_logic.erl
M	src/logic/olm_identity_logic.erl
M	src/logic/organization_admin_logic.erl
M	src/logic/organization_member_logic.erl
M	src/logic/organization_owner_activation_logic.erl
M	src/logic/passport_logic.erl
M	src/logic/push_notification_logic.erl
M	src/logic/rtc_room_logic.erl
M	src/logic/user_collect_logic.erl
M	src/logic/user_deletion_logic.erl
M	src/logic/user_denylist_logic.erl
M	src/logic/user_logic.erl
M	src/logic/webrtc_journal_delivery.erl
M	src/logic/webrtc_journal_transition.erl
M	src/logic/webrtc_room_session.erl
M	src/logic/webrtc_signal.erl
M	src/logic/webrtc_ws_logic.erl
M	src/logic/workspace_logic.erl
M	src/moderation/moderation_business.erl
M	src/msg_journal_auth_lease.erl
M	src/msg_journal_c2c_action_revoke_edit.erl
M	src/msg_journal_c2c_delivery.erl
M	src/msg_journal_c2c_event.erl
M	src/msg_journal_c2c_lease_cache.erl
M	src/msg_journal_c2c_sequence.erl
M	src/msg_journal_c2g_control_projection.erl
M	src/msg_journal_c2g_delivery.erl
M	src/msg_journal_c2g_event.erl
M	src/msg_journal_c2g_leave.erl
M	src/msg_journal_c2g_send.erl
M	src/msg_journal_device_ack.erl
M	src/msg_journal_lease_revoke.erl
M	src/msg_journal_projector.erl
M	src/msg_journal_writer.erl
M	src/msg_journal_ws_session.erl
M	src/push_provider_jpush_http.erl
M	src/repo/app_ddl_repo.erl
M	src/repo/attachment_repo.erl
M	src/repo/bot_repo.erl
M	src/repo/c2c_action_feed_repo.erl
M	src/repo/channel_admin_repo.erl
M	src/repo/channel_invitation_repo.erl
M	src/repo/channel_message_repo.erl
M	src/repo/channel_order_repo.erl
M	src/repo/channel_repo.erl
M	src/repo/channel_subscription_repo.erl
M	src/repo/channel_webhook_repo.erl
M	src/repo/enterprise_application_credential_repo.erl
M	src/repo/enterprise_asset_repo.erl
M	src/repo/enterprise_attachment_retention_repo.erl
M	src/repo/enterprise_channel_message_repo.erl
M	src/repo/enterprise_directory_member_repo.erl
M	src/repo/enterprise_directory_repo.erl
M	src/repo/enterprise_directory_source_read_repo.erl
M	src/repo/enterprise_directory_source_repo.erl
M	src/repo/enterprise_external_identity_repo.erl
M	src/repo/enterprise_friend_request_repo.erl
M	src/repo/enterprise_group_repo.erl
M	src/repo/enterprise_integration_access_key_repo.erl
M	src/repo/enterprise_integration_system_repo.erl
M	src/repo/enterprise_internal_access_repo.erl
M	src/repo/enterprise_internal_idempotency_repo.erl
M	src/repo/enterprise_internal_signature_repo.erl
M	src/repo/enterprise_message_origin_repo.erl
M	src/repo/enterprise_message_repo.erl
M	src/repo/enterprise_oa_login_repo.erl
M	src/repo/enterprise_owner_claim_repo.erl
M	src/repo/enterprise_webhook_config_repo.erl
M	src/repo/feedback_reply_repo.erl
M	src/repo/friend_repo.erl
M	src/repo/fts_user_repo.erl
M	src/repo/group_history_access_repo.erl
M	src/repo/group_member_repo.erl
M	src/repo/group_notice_repo.erl
M	src/repo/group_random_code_repo.erl
M	src/repo/group_repo.erl
M	src/repo/group_schedule_repo.erl
M	src/repo/group_vote_repo.erl
M	src/repo/micro_community_access_repo.erl
M	src/repo/moment_post_repo.erl
M	src/repo/moment_timeline_repo.erl
M	src/repo/msg_archive_repo.erl
M	src/repo/msg_c2c_repo.erl
M	src/repo/msg_c2g_repo.erl
M	src/repo/msg_c2g_timeline_repo.erl
M	src/repo/msg_delivery_repo.erl
M	src/repo/msg_journal_c2c_action_revoke_edit_projection.erl
M	src/repo/msg_journal_c2c_cutover_repo.erl
M	src/repo/msg_journal_c2c_projector_callback.erl
M	src/repo/msg_journal_c2g_cutover_repo.erl
M	src/repo/msg_journal_c2g_projection.erl
M	src/repo/msg_journal_lease_repo.erl
M	src/repo/msg_read_repo.erl
M	src/repo/msg_s2c_repo.erl
M	src/repo/msg_store_repo.erl
M	src/repo/organization_member_repo.erl
M	src/repo/organization_member_role_repo.erl
M	src/repo/organization_repo.erl
M	src/repo/personal_history_repo.erl
M	src/repo/personal_message_order_repo.erl
M	src/repo/user_denylist_repo.erl
M	src/repo/user_device_repo.erl
M	src/repo/user_repo.erl
M	src/repo/user_tag_repo.erl
M	src/repo/workspace_member_repo.erl
M	src/repo/workspace_repo.erl
M	src/textguard_pb.erl
M	test/README.md
M	test/acceptance/features/run_product_feature_matrix.sh
M	test/acceptance/postgres/run_rest_api_tests.sh
M	test/adm/adm_app_version_handler_tests.erl
M	test/adm/adm_channel_handler_tests.erl
M	test/adm/adm_group_handler_tests.erl
M	test/api/adm_enterprise_governance_routes_tests.erl
M	test/api/app_manifest_handler_tests.erl
M	test/api/auth_middleware_api_v1_tests.erl
M	test/api/auth_middleware_tests.erl
M	test/api/bot_handler_tests.erl
M	test/api/channel_handler_tests.erl
M	test/api/client_ack_persistence_tests.erl
M	test/api/e2ee_throttle_scope_config_tests.erl
M	test/api/enterprise_admin_governance_pg_checks.erl
M	test/api/enterprise_app_credential_lifecycle_http_pg_tests.erl
M	test/api/enterprise_asset_garage_pg_checks.erl
M	test/api/enterprise_asset_param_http_tests.erl
M	test/api/enterprise_channel_webhook_read_param_http_tests.erl
M	test/api/enterprise_channel_write_http_checks.erl
M	test/api/enterprise_channel_write_param_http_tests.erl
M	test/api/enterprise_cs_seat_read_param_http_tests.erl
M	test/api/enterprise_cs_seat_write_param_http_tests.erl
M	test/api/enterprise_cursor_domain_http_checks.erl
M	test/api/enterprise_directory_admin_http_pg_tests.erl
M	test/api/enterprise_directory_member_access_tests.erl
M	test/api/enterprise_directory_member_http_checks.erl
M	test/api/enterprise_directory_provision_param_http_tests.erl
M	test/api/enterprise_directory_source_read_http_checks.erl
M	test/api/enterprise_directory_source_read_param_http_tests.erl
M	test/api/enterprise_directory_sync_param_http_tests.erl
M	test/api/enterprise_friend_request_param_http_tests.erl
M	test/api/enterprise_governance_deliveries_param_http_tests.erl
M	test/api/enterprise_group_list_members_param_http_tests.erl
M	test/api/enterprise_group_param_http_tests.erl
M	test/api/enterprise_group_read_patch_param_http_tests.erl
M	test/api/enterprise_group_roles_archive_param_http_tests.erl
M	test/api/enterprise_hmac_test_support.erl
M	test/api/enterprise_ibs_security_param_http_tests.erl
M	test/api/enterprise_identity_bind_param_http_tests.erl
M	test/api/enterprise_identity_contract_http_checks.erl
M	test/api/enterprise_identity_resolve_param_http_tests.erl
M	test/api/enterprise_identity_revoke_directory_param_http_tests.erl
M	test/api/enterprise_integration_binding_http_pg_tests.erl
M	test/api/enterprise_internal_audit_http_checks.erl
M	test/api/enterprise_internal_audit_policy_pg_tests.erl
M	test/api/enterprise_internal_auth_domain_dispatch_tests.erl
M	test/api/enterprise_internal_authorization_http_checks.erl
M	test/api/enterprise_internal_file_garage_checks.erl
M	test/api/enterprise_internal_pg_tests.erl
M	test/api/enterprise_internal_rate_http_tests.erl
M	test/api/enterprise_internal_read_pg_tests.erl
M	test/api/enterprise_internal_self_auth_tests.erl
M	test/api/enterprise_internal_signature_http_tests.erl
M	test/api/enterprise_internal_signature_tests.erl
M	test/api/enterprise_internal_source_gates_tests.erl
M	test/api/enterprise_internal_wiring_http_tests.erl
M	test/api/enterprise_membership_message_param_http_tests.erl
M	test/api/enterprise_message_authorization_http_checks.erl
M	test/api/enterprise_message_channel_boundary_tests.erl
M	test/api/enterprise_message_direct_param_http_tests.erl
M	test/api/enterprise_message_group_param_http_tests.erl
M	test/api/enterprise_mobile_bootstrap_http_tests.erl
M	test/api/enterprise_oa_expiry_http_checks.erl
M	test/api/enterprise_oa_login_http_tests.erl
M	test/api/enterprise_oa_login_pg_tests.erl
M	test/api/enterprise_oa_login_three_gap_pg_checks.erl
M	test/api/enterprise_oa_provision_idempotency_pg_tests.erl
M	test/api/enterprise_oa_role_source_pg_tests.erl
M	test/api/enterprise_oa_sso_compat_http_tests.erl
M	test/api/enterprise_oa_sso_exchange_param_http_tests.erl
M	test/api/enterprise_oa_zero_touch_e2e_http_tests.erl
M	test/api/enterprise_project_read_param_http_tests.erl
M	test/api/enterprise_sso_issue_param_http_tests.erl
M	test/api/enterprise_sso_wiring_tests.erl
M	test/api/enterprise_webhook_app_param_http_tests.erl
M	test/api/enterprise_webhook_delivery_http_checks.erl
M	test/api/enterprise_webhook_handler_tests.erl
M	test/api/enterprise_webhook_system_param_http_tests.erl
M	test/api/enterprise_webhook_write_http_checks.erl
M	test/api/enterprise_workspace_read_param_http_tests.erl
M	test/api/enterprise_workspace_write_http_checks.erl
M	test/api/enterprise_workspace_write_param_http_tests.erl
M	test/api/face_to_face_http_tests.erl
M	test/api/feature_gate_middleware_tests.erl
M	test/api/group_handler_tests.erl
M	test/api/group_member_handler_tests.erl
M	test/api/group_member_join_auth_tests.erl
M	test/api/group_notice_handler_tests.erl
M	test/api/group_schedule_handler_tests.erl
M	test/api/healthz_handler_tests.erl
M	test/api/intbe02_http_support.erl
M	test/api/intbe02_sso_support.erl
M	test/api/internal-api-coverage/CASE_CATALOG.tsv
M	test/api/internal-api-coverage/CHECKPOINT.md
M	test/api/internal-api-coverage/CONTRACT_DRIFT.md
M	test/api/internal-api-coverage/ENDPOINT_MATRIX.md
M	test/api/internal-api-coverage/EVIDENCE_INDEX.md
M	test/api/internal-api-coverage/INVENTORY.md
M	test/api/internal-api-coverage/RUN_STATE.md
M	test/api/internal-api-coverage/params/params-a.md
M	test/api/internal-api-coverage/params/params-b.md
M	test/api/internal-api-coverage/params/params-c.md
M	test/api/journal_typing_passthrough_tests.erl
M	test/api/msg_c2c_offline_storage_tests.erl
M	test/api/msg_c2g_offline_storage_tests.erl
M	test/api/msg_handler_tests.erl
M	test/api/msg_history_context_tests.erl
M	test/api/msg_s2c_offline_storage_tests.erl
M	test/api/oa-zero-touch-release-readiness/SECURITY_RESIDUAL_RISKS.md
M	test/api/oa-zero-touch/DECISIONS.md
M	test/api/offline_pull_retry_tests.erl
M	test/api/qr_login_claim_acceptance_tests.erl
M	test/api/rtc_room_handler_tests.erl
M	test/api/seat_console_routes_tests.erl
M	test/api/throttle_middleware_tests.erl
M	test/api/user_denylist_handler_tests.erl
M	test/api/web_human_routes_tests.erl
M	test/api/web_human_ws_tests.erl
M	test/api/websocket_delivery_parse_tests.erl
M	test/api/websocket_handler_tests.erl
M	test/api/websocket_sender_sync_provenance_tests.erl
M	test/api/workspace_unread_http_checks.erl
M	test/common/eunit_runner.erl
M	test/common/inttest_marker_db.erl
M	test/common/isolated_pg_fixture.erl
M	test/common/pure_mock_fixture.erl
M	test/common/test_config.erl
M	test/ds/auth_ds_tests.erl
M	test/ds/bot_ds_tests.erl
M	test/ds/c2g_delivery_read_separation_tests.erl
M	test/ds/cache_authority_error_tests.erl
M	test/ds/cache_channel_commit_tests.erl
M	test/ds/cache_permission_authority_tests.erl
M	test/ds/cache_security_hooks_tests.erl
M	test/ds/channel_ds_idempotency_tests.erl
M	test/ds/channel_ds_tests.erl
M	test/ds/channel_message_ds_tests.erl
M	test/ds/channel_webhook_ds_tests.erl
M	test/ds/config_ds_tests.erl
M	test/ds/device_revocation_tests.erl
M	test/ds/friend_ds_tests.erl
M	test/ds/geo_regions_ds_tests.erl
M	test/ds/group_dissolve_snapshot_tests.erl
M	test/ds/group_ds_tests.erl
M	test/ds/group_member_ds_tests.erl
M	test/ds/group_member_workspace_subset_tests.erl
M	test/ds/group_notice_transaction_tests.erl
M	test/ds/message_ds_tests.erl
M	test/ds/micro_community_refund_tests.erl
M	test/ds/moment_atomic_binding_tests.erl
M	test/ds/msg_c2c_ds_tests.erl
M	test/ds/msg_journal_lease_revoke_wiring_tests.erl
M	test/ds/msg_journal_ws_session_tests.erl
M	test/ds/msg_operation_ds_tests.erl
M	test/ds/push_notification_ds_tests.erl
M	test/ds/user_denylist_ds_tests.erl
M	test/ds/user_ds_tests.erl
M	test/ds/web_device_session_binding_tests.erl
M	test/ds/web_human_auth_tests.erl
M	test/ds/wechat_mini_identity_ds_tests.erl
M	test/ds/workspace_archive_closure_tests.erl
M	test/ds/workspace_org_default_relation_tests.erl
M	test/e2e/anchor_scan.sh
M	test/e2e/e2e01_leg.erl
M	test/e2e/e2e12_migration_replay.sh
M	test/e2e/e2e_infra_smoke_tests.erl
M	test/e2ee_safety_contract_tests.erl
M	test/enterprise_oa_sso_tests.erl
M	test/features/customer_service/application/cs_closure_tests.erl
M	test/features/customer_service/infrastructure/cs_pg_ai_consume_tests.erl
M	test/features/customer_service/infrastructure/cs_seat_transaction_pg_tests.erl
M	test/features/customer_service/infrastructure/cs_transfer_capacity_pg_tests.erl
M	test/features/enterprise_business/application/asset/eb_asset_it_lib.erl
M	test/features/enterprise_business/application/asset/eb_asset_it_scenarios.erl
M	test/features/enterprise_business/application/asset/eb_asset_tests.erl
M	test/features/enterprise_business/application/auth/eb_auth_tests.erl
M	test/features/enterprise_business/application/eb_ports_tests.erl
M	test/features/enterprise_business/application/message/eb_message_app_tests.erl
M	test/features/enterprise_business/application/retention/eb_message_retention_tests.erl
M	test/features/enterprise_business/infrastructure/eb_asset_store_tests.erl
M	test/features/enterprise_business/infrastructure/eb_pg_test_fixture.erl
M	test/features/enterprise_business/infrastructure/eb_purge_orphan_asset_pg_tests.erl
M	test/features/enterprise_business/infrastructure/eb_retention_pg_tests.erl
M	test/features/enterprise_business/interfaces/eb_seat_send_protocol_tests.erl
M	test/features/enterprise_business/interfaces/eb_tenant_handler_tests.erl
M	test/imboy_quality_ct03_migration_SUITE.erl
M	test/integration/bot_e2e_tests.erl
M	test/integration/conversation_pin_delete_integration_tests.erl
M	test/integration/e2ee_c2g_message_pipeline_integration_tests.erl
M	test/integration/e2ee_message_pipeline_integration_tests.erl
M	test/integration/group_schedule_remind_pg_tests.erl
M	test/integration/micro_community_owned_http_fixture.erl
M	test/integration/msg_forward_integration_tests.erl
M	test/integration/msg_reaction_integration_tests.erl
M	test/integration/msg_reply_integration_tests.erl
M	test/integration/v2_frame_e2e_tests.erl
M	test/lib/attachment_lifecycle_v5_w403_predecessor_intent.erl
M	test/lib/attachment_lifecycle_v5_w601_w2_pending_tests.erl
M	test/lib/attachment_lifecycle_v5_w601_w2_upload_tests.erl
M	test/lib/attachment_w403_http_fixture.erl
M	test/lib/data_disposition_tests.erl
M	test/lib/elib_cnv_tests.erl
M	test/lib/elib_pg_named_pg_tests.erl
M	test/lib/elib_str_tests.erl
M	test/lib/elib_tsid_registration_guard_tests.erl
M	test/lib/imboy_app_registry_validate_tests.erl
M	test/lib/imboy_app_tests.erl
M	test/lib/imboy_cluster_tests.erl
M	test/lib/imboy_migrate_tests.erl
M	test/lib/imboy_pg_connection_tests.erl
M	test/lib/imboy_policy_tests.erl
M	test/lib/imboy_runtime_tests.erl
M	test/lib/imboy_syn_tests.erl
M	test/lib/imboy_ws_action_registry_tests.erl
M	test/lib/log_redact_tests.erl
M	test/lib/msg_journal_writer_tests.erl
M	test/lib/organization/organization_default_workspace_tests.erl
M	test/lib/organization/organization_invitation_app_tests.erl
M	test/lib/organization/organization_invite_code_app_tests.erl
M	test/lib/organization/organization_invite_race_pg_checks.erl
M	test/lib/organization/organization_join_orchestrator_tests.erl
M	test/lib/organization/organization_membership_journey_pg_checks.erl
M	test/lib/organization/organization_workspace_access_tests.erl
M	test/lib/qianfan_deadline_tests.erl
M	test/lib/textguard_export_tests.erl
M	test/lib/throttle_lifecycle_tests.erl
M	test/logic/adm_moderation_logic_tests.erl
M	test/logic/ai_agent_reply_tests.erl
M	test/logic/ai_agent_runtime_tests.erl
M	test/logic/attach_logic_tests.erl
M	test/logic/attachment_lifecycle_v5_confirm_pg_tests.erl
M	test/logic/attachment_v3_download_contract_tests.erl
M	test/logic/bot_logic_tests.erl
M	test/logic/channel_creation_recovery_tests.erl
M	test/logic/channel_fanout_tests.erl
M	test/logic/channel_logic_message_tests.erl
M	test/logic/channel_logic_notify_tests.erl
M	test/logic/channel_logic_order_admin_refund_tests.erl
M	test/logic/channel_logic_order_refund_tests.erl
M	test/logic/channel_logic_tests.erl
M	test/logic/channel_webhook_logic_tests.erl
M	test/logic/enterprise_asset_driver_pg_tests.erl
M	test/logic/enterprise_asset_recovery_tests.erl
M	test/logic/enterprise_channel_message_v323_pg_tests.erl
M	test/logic/enterprise_directory_logic_tests.erl
M	test/logic/enterprise_directory_member_logic_tests.erl
M	test/logic/enterprise_directory_source_config_logic_tests.erl
M	test/logic/enterprise_directory_sync_admission_tests.erl
M	test/logic/enterprise_directory_sync_logic_tests.erl
M	test/logic/enterprise_full_api_pg_tests.erl
M	test/logic/enterprise_group_source_decouple_pg_tests.erl
M	test/logic/enterprise_identity_group_pg_tests.erl
M	test/logic/enterprise_identity_source_scoped_pg_tests.erl
M	test/logic/enterprise_internal_ops_tests.erl
M	test/logic/enterprise_message_human_sender_pg_tests.erl
M	test/logic/enterprise_message_id_tests.erl
M	test/logic/enterprise_message_push_pg_tests.erl
M	test/logic/enterprise_message_system_sender_pg_tests.erl
M	test/logic/enterprise_msg_asset_webhook_pg_tests.erl
M	test/logic/enterprise_oa_login_logic_tests.erl
M	test/logic/enterprise_webhook_cursor_tests.erl
M	test/logic/enterprise_webhook_governance_pg_tests.erl
M	test/logic/enterprise_webhook_v324_pg_tests.erl
M	test/logic/friend_confirm_authorization_pg_tests.erl
M	test/logic/friend_logic_tests.erl
M	test/logic/group_invite_logic_tests.erl
M	test/logic/group_logic_tests.erl
M	test/logic/group_member_logic_tests.erl
M	test/logic/group_notice_logic_tests.erl
M	test/logic/group_schedule_logic_tests.erl
M	test/logic/group_scope_tests.erl
M	test/logic/group_vote_concurrency_pg_tests.erl
M	test/logic/identity_lookup_failure_tests.erl
M	test/logic/message_router_logic_tests.erl
M	test/logic/messaging_logic_tests.erl
M	test/logic/micro_community_access_tests.erl
M	test/logic/moderation_action_logic_tests.erl
M	test/logic/moment_logic_tests.erl
M	test/logic/moment_media_validation_tests.erl
M	test/logic/msg_c2c_logic_tests.erl
M	test/logic/msg_c2g_logic_tests.erl
M	test/logic/msg_c2s_logic_tests.erl
M	test/logic/msg_forward_logic_tests.erl
M	test/logic/msg_journal_auth_lease_tests.erl
M	test/logic/msg_journal_backlog_delivery_tests.erl
M	test/logic/msg_journal_c2c_cutover_tests.erl
M	test/logic/msg_journal_c2c_lease_cache_tests.erl
M	test/logic/msg_rate_logic_tests.erl
M	test/logic/msg_send_rate_limit_tests.erl
M	test/logic/olm_shared_group_authorization_pg_tests.erl
M	test/logic/organization_departure_tests.erl
M	test/logic/organization_member_logic_tests.erl
M	test/logic/project_logic_tests.erl
M	test/logic/push_notification_logic_tests.erl
M	test/logic/rtc_room_logic_tests.erl
M	test/logic/user_denylist_logic_tests.erl
M	test/logic/user_logic_tests.erl
M	test/logic/workspace_admin_tests.erl
M	test/logic/workspace_archive_tests.erl
M	test/logic/workspace_departure_tests.erl
M	test/logic/workspace_logic_tests.erl
M	test/msg_delivery_SUITE.erl
M	test/msg_journal_c2c_action_projection_tests.erl
M	test/msg_journal_c2c_action_revoke_edit_projection_tests.erl
M	test/msg_journal_c2c_action_revoke_edit_tests.erl
M	test/msg_journal_c2c_delivery_tests.erl
M	test/msg_journal_c2g_quote_burn_tests.erl
M	test/msg_journal_device_ack_tests.erl
M	test/msg_journal_device_cursor_projection_tests.erl
M	test/msg_journal_lease_revoke_tests.erl
M	test/msg_journal_m05_chain_tests.erl
M	test/msg_journal_m07_ws_session_drill_tests.erl
M	test/msg_journal_projector_c2c_domain_tests.erl
M	test/msg_journal_projector_tests.erl
M	test/msg_journal_release_lifecycle_tests.erl
M	test/performance/msg_send_performance_tests.erl
M	test/repo/ac04_e2ee_off_archive_db_tests.erl
M	test/repo/attachment_avatar_dual_form_tests.erl
M	test/repo/attachment_lifecycle_v5_w401_hold_entrypoints_tests.erl
M	test/repo/attachment_lifecycle_v5_w401_rollback_tests.erl
M	test/repo/attachment_repo_tests.erl
M	test/repo/bot_repo_tests.erl
M	test/repo/c2c_action_receipt_pg_tests.erl
M	test/repo/channel_admin_repo_tests.erl
M	test/repo/channel_invitation_repo_tests.erl
M	test/repo/channel_webhook_repo_tests.erl
M	test/repo/enterprise_admin_governance_pg_tests.erl
M	test/repo/enterprise_direct_order_pg_tests.erl
M	test/repo/enterprise_directory_member_pg_checks.erl
M	test/repo/enterprise_directory_source_read_pg_checks.erl
M	test/repo/enterprise_directory_source_repo_tests.erl
M	test/repo/enterprise_directory_sync_pg_tests.erl
M	test/repo/enterprise_directory_user_delete_pg_checks.erl
M	test/repo/enterprise_group_attachment_pg_tests.erl
M	test/repo/enterprise_internal_foundation_pg_tests.erl
M	test/repo/enterprise_owner_claim_pg_tests.erl
M	test/repo/enterprise_rc_concurrency_pg_tests.erl
M	test/repo/enterprise_source_person_r20_default_preflight_pg_tests.erl
M	test/repo/enterprise_source_person_r20_pg_tests.erl
M	test/repo/enterprise_webhook_migration_pg_tests.erl
M	test/repo/group_schedule_repo_tests.erl
M	test/repo/msg_archive_backfill_window_tests.erl
M	test/repo/msg_c2g_repo_tests.erl
M	test/repo/msg_expire_read_filter_pg_tests.erl
M	test/repo/msg_journal_c2g_cutover_repo_tests.erl
M	test/repo/msg_read_repo_tests.erl
M	test/repo/organization_member_repo_integration_tests.erl
M	test/repo/organization_member_repo_tests.erl
M	test/repo/organization_repo_tests.erl
M	test/repo/personal_order_delivery_pg_tests.erl
M	test/repo/personal_order_legacy_migration_pg_tests.erl
M	test/repo/push_token_contract_pg_tests.erl
M	test/repo/workspace_departure_pg_tests.erl
M	test/rest/specs/api_v1_friend.md
M	test/rest/suites/api_v1_friend_SUITE.erl
M	test/rest/suites/api_v1_group_SUITE.erl
M	test/rest/support/rest_fixture.erl
M	test/scripts/imboy/cs_deploy_unit_test.sh
M	test/scripts/imboy/customer_service_deploy_test.sh
M	test/scripts/imboy/customer_service_internal_http_gate.sh
M	test/scripts/imboy/deploy_sequence_test.sh
M	test/scripts/imboy/fixtures/compose_manifest.json
M	test/scripts/imboy/group_schedule_remind_pg_gate.sh
M	test/scripts/imboy/migrate_gate_test.sh
M	test/scripts/imboy/restore_guard_test.sh
M	test/scripts/imboy/test_api_internal_postman_collection.py
M	test/scripts/imboy/test_deploy_script_paths.py
M	test/scripts/imboy/test_makefile.py
M	test/scripts/test_api_internal.py
M	test/scripts/test_enterprise_release_manifest.py
M	test/scripts/test_file_size_ratchet.py
M	test/scripts/test_generate_product_features.py
M	test/scripts/test_governance_controls.py
M	test/scripts/test_message_reliability_contracts.py
M	test/scripts/test_rule_registry.py
M	test/scripts/test_verify_product_feature_artifacts.py
M	test/smoke/journal_release_boot.sh
M	test/stress/group_member_limit_stress_tests.erl
M	test/stress/high_concurrency_stress_tests.erl
M	test/support/textguard_business_fixture.erl
M	test/talk_record/attachment_artifact_reader_tests.erl
M	test/talk_record/talk_record_audio_worker_tests.erl
M	test/talk_record/talk_record_client_fence_tests.erl
M	tools/imboy_quality/imboy_quality_full.erl
```

### 删除（1）

```text
D	test/api/enterprise_oa_login_source_retirement_pg_checks.erl
```

## 完整提交表

`merge` 为多父提交；`commit` 为非合并提交。

```text
类型	作者日期	完整提交 ID
commit	2026-12-19	3272e4d099b5f733123625c8ff572a07ea19657d
commit	2026-12-19	c23983b360ba3294d66aa9a53b794a00a2a74aa6
commit	2026-12-19	05e4838beebcfb930f3b8acfda29f3a2a0c96653
commit	2026-12-19	8df950e55b26446da298f6721e8b24ecaf15f305
commit	2026-12-19	dd04da0fe6a0d3fcd44608bcf49c3de43323ddc2
commit	2026-12-19	5c290f327b0d96d0541977f54d9c0868f736dd84
commit	2026-12-19	fa25347d1005647a39862a66a12a38802cfe0cbb
commit	2026-12-19	33772fcc49efdbf1810d56961ed2b34ca9f56718
commit	2026-12-19	9e549ec973ec8ae3e21ab78eaa6eb82802f6ff2c
commit	2026-12-19	e6a6e47a579509e6d81efb7a5e570df2c342aaea
commit	2026-12-19	5549c84811cd09bdc723aac62de4d0925a532cda
commit	2026-12-19	4b214e54311e936e9fc69b1fcd4c69a0b48ebfe0
commit	2026-12-19	494b16cca11cb3dacc2415859e8521e3fdbb02f5
commit	2026-12-19	7cfb7b6705c23bda940a14d364d7bb42aec99104
commit	2026-12-19	2e6064a16030681bd20db2acc863097551598e3b
commit	2026-12-19	cdf5e82f1f2b1a1c9af048051451d7c3f24bca2f
commit	2026-12-19	699de3d60da041d47f207934a0f8f6c5632bc7c6
commit	2026-12-19	333a4938ddb24c9efe844f6a196f6ca1a25e1741
commit	2026-12-19	bd53551226208b27fe8a84d1e2f67b39adf1f95c
commit	2026-12-19	574a86d3081430e74fe8718c2aa93b0bfcadccd5
commit	2026-12-19	38ba923dfde3832e2f18cf6f5924261316581e62
commit	2026-12-19	a5210ce23d6c1c70198922ad0ec23867bd986a81
commit	2026-12-19	adb9f4d30b5b735d640884c9c105d08ecd3c0086
commit	2026-12-19	f7f24a9fa4b681ff9baa2ab1c5765f17270381e0
commit	2026-12-19	b519c255076878efee3407d2a92f4ab98e7955e5
commit	2026-12-19	c779f74d250e38339990d5e1183edb7796633fdc
commit	2026-12-19	a55ffbf1af23b66fc968de3539ee0fdb48bdb6e8
commit	2026-12-19	b0d6d77ceeb2cb301c2f791f9e6755f042c53d01
commit	2026-12-19	5ed00114f4881626e3b128bd2d88582e3b58112c
commit	2026-12-19	7e75719fa3958547ff7f32d2f185d57355755792
commit	2026-12-19	6a5636e4f14ee60042ef20a75613859ae9091aa6
commit	2026-12-19	00b78967e6d8e733e5823d58bf044ca0e75a1028
commit	2026-12-19	2adaa2a5b27dc21b2cab4db7a365643a86d06bcc
commit	2026-12-19	60d4ca3d77e228640549e96244be950f14971652
commit	2026-12-19	04e97b3bff9e7e474c0783180e23687625919b69
commit	2026-12-19	dfe8108e0d2785d2f54120d06f38191591d3d356
commit	2026-12-19	6dddc390698e7e843519c5537bb8250fce873d23
commit	2026-12-18	5bdf1ccecb3995a0406f8da52b3241ebd6579e49
commit	2026-12-18	12162a5af9c3b9e08d3de434a18a5afa23a9212a
commit	2026-12-19	6b7a0ac39eec96f8533df48ad2324935a1eff13d
commit	2026-12-19	0426d977fe0179caefa193196df69fd867d496a8
commit	2026-12-19	204f9eb4b5e4be437035e247c539adf4056277ff
commit	2026-12-19	23dbc985d9d22da749ab0fada73262772f0386ee
commit	2026-12-19	e44bee9142456cb28d80b9d49a724530a2bf09ce
commit	2026-12-19	5cd9f6fcc5bbcb693327d6a223babad8a08130e2
commit	2026-12-19	0885c1ed5dcad5eaa887e65ef68b774f4389d06d
commit	2026-12-19	c3efdad4557ed26741b452ff0d673db25cdc863f
commit	2026-12-19	94679a4d6f1d406001890ff28435aefbb3fe0d41
commit	2026-12-19	25fe9b01418caa2cceec8f89a986324e0b7d9770
commit	2026-12-19	16f04d7d9f0472c4d3624b49db1ab6c6927b5336
commit	2026-12-19	19836b791a4898ae711d25484bf2364d9dfcdf99
commit	2026-12-19	02b986d46320d95cf31306492d3fd9a1b1589444
commit	2026-12-19	dcf6db502fd3726990799f10284d0dce8832604e
commit	2026-12-18	59194f5a8a46ada2995f7dcc82c7fca86b78e12a
commit	2026-12-18	6b62a849c8d4687cfb8d3064a92f8185acf07879
commit	2026-12-18	57861eca51ec08dc73d784b419cb30452f00cb36
commit	2026-12-18	50d9f1247e528c09a676e09cbf030e0b5ede8aa1
commit	2026-12-18	d3a31707e51075ab9ed198abfc3e426269b81953
commit	2026-12-18	3a2c041146b699449a4515ce0cca4c9151e2a843
commit	2026-12-18	bb0e7f0c848ba9351b3bbbadeaf889d259a1f646
commit	2026-12-18	437303d955ee3928f4606f1616bae2bc2b280793
commit	2026-12-18	8fc8b4b10faaee8540dcb1429460940b58d441ca
commit	2026-12-18	c5003d581b07be184932d04f692d4df6282d6b21
commit	2026-12-18	856cb9132361dce9f3e6780c41a8335ecf6da971
commit	2026-12-18	a3ef94aea5ecb26a66dc1888a991574b8b3a3c96
commit	2026-12-18	b22fe0c7341c331170a3597f8b0efeb0f06876f0
commit	2026-12-18	5494b31d0404bd3cc99eedceb3c695717d977ee0
commit	2026-12-18	95f55eac6e4ddb0cf460a3e9dc51c5c7e6a9996e
commit	2026-12-18	52bb91c9d951273781f5050713503faf4d6885ce
commit	2026-12-18	ed51bc81e27a6365d2b6452ff3fb7f76714634c4
commit	2026-12-18	fe448b63153ba567325a3921e30d16ad053cc2e9
commit	2026-12-18	8f443521a587ee3fc4317f9c0b7369c4f9b989db
commit	2026-12-18	1a7a9ef8efa23ba3c1e54a79ae8c1bdd8a83137d
commit	2026-12-18	02368b5fa78ab58c18b6f522659d291da6b4d85f
commit	2026-12-18	a7a732324f5b2d4b61c75ee745574d3f6ffe3320
commit	2026-12-18	e4f7935889ca41486f1c0d5ca51b13e322fa8a31
commit	2026-12-18	f9dd69b8c98eb15ab998d269e881b5b516efe40f
commit	2026-12-18	f69ccf8930bfc240e7648ac89653c01f88862fce
commit	2026-12-18	9c273375683c6a803710310e3b13d60a71cdb8e4
commit	2026-12-18	c4665c86f28abb06788553f7762057613bc906a8
commit	2026-12-18	a02fad8e5a3153a0288fcb7caccc7010f5ac49c1
commit	2026-12-18	488ff051dd583e4a7fb5d29c39f9fc677f02f2f2
commit	2026-12-18	8f799f24d8cff2905fd5bff10c75957005fbe827
commit	2026-12-18	0c274827f92b8d7adebe7eab10b08d101f654ef1
commit	2026-12-18	cc15ee708a978adeb97d21abca0a948a5fb3a830
commit	2026-12-17	122edfd614c96d96b5c8f3d8e5819ac3a1297fae
commit	2026-12-17	6773771fa385662e1677c2bfe0bb37003f5481ca
commit	2026-12-17	958a6d5c67e3661473c7cd57114a4cfb9040580c
merge	2026-12-17	cb2f50ca9a9bab87a9ac76d6b7c479d217bf3b99
commit	2026-12-17	f0e845b90a466ae3482c7563aff60d6cd767d6e2
commit	2026-12-17	409c2100577dc180a0da8c5bb2dbd0a1c7d21e32
commit	2026-12-17	f780cd1427679e90d0c38a85671a3e46ac463fd5
commit	2026-12-17	f251cc8dabc43c1e1a72aa3a9eafe7c0ad60624b
commit	2026-12-17	f273ea5e905eb652193561ac8c012bad3a747a9f
commit	2026-12-17	776f0a0809d8fa2950e9af03a999cd49f858f6a5
commit	2026-12-17	9bb5d1461a95ba8e397a104b1e3df73bda5e9341
commit	2026-12-17	c4c9db05453e516a96eb3c73f7a61c75e628ad97
commit	2026-12-17	7649a8a2aa9662653571fdde5203af9727b7a3c0
commit	2026-12-17	d7ec74e32a08e6208a6d60a74201a0dea2ed3ff6
commit	2026-12-17	10c08bfc750c173a25c0257d265b15c72b3f6d2e
commit	2026-12-17	e4c337e734b326f30627b576038646cb540529a2
commit	2026-12-17	abd25ceabca7668b5ba2c7e67aeb5f84df98bc5e
commit	2026-12-17	e8b95a31dd88b94309950ca746f7a3c850bba757
commit	2026-12-17	663e76ec72d2dcef0160ef82513c1c0c54a21353
commit	2026-12-17	3ba17abf97713856e14e6695249442ef314b03d6
commit	2026-12-17	2dda314482eb9f2e7e96008790f7d28554417a21
commit	2026-12-17	f2a73ec4218791a3ece247438fb9646d2883caf5
commit	2026-12-17	c22c817b98070b1213d94e2472dafce475cbb1c3
commit	2026-12-17	55f42cf5c67b451884e522a41c2b615c478c0857
commit	2026-12-17	37d1414692bb325d879c15f9b5a9384ce547239c
commit	2026-12-17	9cea4456a10cc96d6e969141a8a4f36e2b6c4098
commit	2026-12-17	86a71e46225dc473ff735b896ffefce91c8f82b9
commit	2026-12-17	27b779b773ba9d6a9d582a7f18e47d0bc4cb3438
commit	2026-12-17	613291503c9fd2529280bee180d8436b9eb9eb1a
commit	2026-12-17	6a3d71c58fe875d8bddf7005d2166a4d6ab7a941
commit	2026-12-17	0ecfb85f24a249e6fee1127c5a0a64cd987262ef
commit	2026-12-17	bf04f69e34b760d64a75fae44d0f39aeb00f17ff
commit	2026-12-17	7b3d7d1ce4c7c75c05f9d11fcd78134908ebb15b
commit	2026-12-17	c8de77587d41d947b4842509914eb963f8c1a6be
commit	2026-12-17	37c4855da0ffd24e5358225146a33e4fcc7973fa
commit	2026-12-17	5fe7456d9b0b1bd9e961e10ad872f65d8e007a63
commit	2026-12-17	d0100fe1c8b46bf6d617f8e9ce8243a28961fbc9
commit	2026-12-17	3297c2e96edf7f1984a106657fe5805b214652ff
merge	2026-12-17	cf10eb7e1f51c7bfdf373db8b19dffa1d0dfcb8c
commit	2026-12-17	3176edc44ee75ef1856df7e1763281073aaac81b
commit	2026-12-17	ca176888ceb729e6d05561db3e173b45de474779
commit	2026-12-17	f1062876173e9ca6c34bdac82f35ddc117bbf231
commit	2026-12-17	43fc76a2c2ee58ea54cac9701ebddbf64ca1aec7
commit	2026-12-17	b72ab701aa24d125b06d6688a004fec81dc8d70e
commit	2026-12-17	60f257b8550d0b65169b283e36ed87a1b09fe263
commit	2026-12-17	9b79909550672c4c2556c8980dcb97ba6f8c28f2
commit	2026-12-17	3ec98c933d9d487e80a7ab37b2b3278c83c9fa22
commit	2026-12-17	73f0c8f93df8055c8a193e0e6f973f8def06f8df
commit	2026-12-17	faa646b0166e4d89ac281c93c980747403a4ffde
commit	2026-12-17	ac5285786bcf0b647fdb89b265466104da8d2e6d
commit	2026-12-17	79fa5368b3a3a1ea6b578122f7997874c4cb5a00
commit	2026-12-17	14fe4c41c1fd9fbc2820b2dcfc312855f35d62ef
commit	2026-12-17	8690eb63071e934f07e664df564b9d99814c627c
commit	2026-12-17	5a3b4a5aae86cceba15c046859cbefe91846a269
commit	2026-12-17	a1f8d19eb22d448b37f76d0458b7ae9a9ca51169
commit	2026-12-17	cb67750cb967d18424ce3641b8f44d15cdaa676d
commit	2026-12-17	59e277b5bff9a68010667710ea7dde28171e4c8e
commit	2026-12-17	1cd81ece01722d5a9696193608ef4161dcb4ddd4
commit	2026-12-17	0e9e3c25ae9269a0154b481a684f7d70c834413d
commit	2026-12-17	d9b87743b152080c58c8d22fb7fb57675b82b7ce
commit	2026-12-17	c940a32d45b3395fef9dd7e9abb4c66e1911636a
commit	2026-12-17	c70c78a54f6f077d0bf228a190a5664072125172
commit	2026-12-17	0c97c1f20ba1fc39cc5c1c403c17e546b3fd2097
commit	2026-12-17	365626af285f33a3d8a4b9adc927068bacd355fd
commit	2026-12-17	2f745d085ee52a97d2055d795023fe0bdcec6286
commit	2026-12-17	800e922886f2cdf896f85299455ea4957b180996
commit	2026-12-16	52601450f687ebe69cff56179523e0b8a73b2a4e
commit	2026-12-16	4c86859fb8a1ce38974432200e305ad1a3cae573
commit	2026-12-17	ebcf7377e008530ba7224c3c5fe99fd00007f178
commit	2026-12-17	fc1e8f0ab384648432bb00d90e321d726da01b66
commit	2026-12-17	353b4318860bb44adcba930e9eb140b50dc0e150
commit	2026-12-17	dd8f8be9f248b806d59dedbf8b621103efd396b0
commit	2026-12-17	81c80301a38139d536b2b810622ad7b6567e904a
commit	2026-12-17	25942ec284f37f36d8dbfb60daa5c7e572d56e14
commit	2026-12-16	92e5eeaa5edad49692e340efb5358814925a8cf9
commit	2026-12-16	8bafb9ccf84c54bc5af07b98a0fc285331102e07
commit	2026-12-16	286f37c6562defa1b0a83a8e336ed7c9ea8f1e81
commit	2026-12-16	9cac0530f0b8ad873b3269c86988c41b7d495251
commit	2026-12-16	ad9f487052b4c9cba8ed35ee28154d56237caa5d
commit	2026-12-16	8bf6c6c55c82ebd940e3ff7f68a4abc28940de31
commit	2026-12-16	b29a0ce4f862f42e97fd6b93ca0df369d21abdf5
commit	2026-12-16	430b28f1850dfff83e7c565e089bbf4b13d63e9c
merge	2026-12-16	dfeb233e9aef382379da1122ac15d3fb3fa915b2
commit	2026-12-15	5ccfd2ef6f041b1c35d08b34f95b2e9ee6693a13
commit	2026-12-15	61d370bdab4f9d0e56b0f8602327d4e89ab05649
commit	2026-12-15	4bc763735478379a3df5144e6004fcab2e57e644
commit	2026-12-15	105891e0ac4bf93f9499a046a04fd830d4c35b36
commit	2026-12-15	b595c4ff5b6e73c1506c2892cc00c04c0ef4dc46
commit	2026-12-15	840273826f7ee093ad0b74cd029a5cb5369a4978
commit	2026-12-15	4e1049a6b5b8667e22d92999cf79803a12d5b46a
commit	2026-12-15	2776d576b724eafb0abf488d4d5551d37cae958d
commit	2026-12-15	31104cd7c48bc11c148df65dbe6c68770b46facb
commit	2026-12-15	0313ba096172ab416a2a3d911c6ec3ed36e23578
commit	2026-12-15	4798c494f66c6ae5759ce6c1df2fc8acd1f426be
commit	2026-12-15	fdafb90ea0308976792da0284ebb43164226f586
commit	2026-12-15	bce610fff85d1a365db7794ff88648e8fddbe061
commit	2026-12-15	bb9c61ab91d8998424bec21720865069953147d9
commit	2026-12-15	02397b345731ce59c0ee764f71922aa223f8b225
commit	2026-12-15	cd4f98675686c93f9a0ca11e8f17181e752b0a8f
commit	2026-12-15	b74110a9b06f30db598428eea282d0c706a58250
commit	2026-12-15	db46eb39274e116242eec72ebaa9170eef082137
commit	2026-12-15	5aa5ef18eb61705d6ec937ef34356d717e789725
commit	2026-12-15	5e9e86a8846be1978a1e9b38588d34c7e178bed8
commit	2026-12-15	a161fda2c9f18cee628efaac88bacbb65c5a80d7
commit	2026-12-15	c64d92d1a1c077effb56fb038f0f2e821aefb395
commit	2026-12-15	4237b91980425b8c568bbdf0cff85f455f479ba4
commit	2026-12-15	bfab56553f1ed5ab312550253220854cbc04767c
commit	2026-12-15	e242cf73a481f4f236b26e0a70ec6d32e29c4f70
commit	2026-12-15	c54bc75a8b504de6d0b234d9463506b245db6b71
commit	2026-12-15	295c866c74158d3a968fc2584a79e90536fd8772
commit	2026-12-15	641cc7fd6db75247c18ac2771e30116ec0a5d556
commit	2026-12-15	455c6bb205d98ae90d1abc710271a6303ad3ca9c
commit	2026-12-15	4da854d36f39e6df200dbd86389c922357cf0bda
commit	2026-12-15	5ee2a9490534628e4c59405d2442bbc5b822ecad
commit	2026-12-15	a96766907d2693fe022b126de8cd108536eaf00a
commit	2026-12-15	c14b169e34633e91557971adb428228868abc6e5
commit	2026-12-15	2db6c80f18d7abada46bcf5f065268f97acb6a0f
commit	2026-12-15	db0ee8170fc574f352ffc744b53e36ca8b5528b9
commit	2026-12-15	68bdf003d459013591ab313895b00cf6da903f95
commit	2026-12-15	1df8744bca9e2b3b14427114701febcd76fa92ec
commit	2026-12-15	37f4188418fce791151aca62c7063971db760f88
commit	2026-12-15	53c442534e88c1c8323320e976b83c0b29768168
commit	2026-12-16	66ec971570d463d3e79151046d6b52f01bb147cd
commit	2026-12-16	8f13c91027f1fc23502a46ee586f191155f22366
commit	2026-12-16	363d3927421ebe78dd6715dfe6247175d9ece03a
commit	2026-12-15	f107f309cd02d238c6d76999dea018af4b43f2c3
commit	2026-12-15	f5997cfc5c24c709e60a52d7704b11be8873ca69
commit	2026-12-15	b0b7b5ff7a665c8be409daaa16e8cbd69d7cf2e5
commit	2026-12-15	dc1c4bb208cf95c516f2324da06a150cf0ee9514
commit	2026-12-15	6eddabd1ef3f245258849c088b4f091c969b3d22
commit	2026-12-15	3bfa5fca20c6be712d6c8cbafc2415063dbe48e6
commit	2026-12-15	1e35d92f2807b76d0639fe30979067405817c37a
commit	2026-12-15	3cbed7cc57244b43dcfbaf0eaed695e755c74889
commit	2026-12-15	7d831c402a67d6fd00c73e22681a8d4dab0c25ea
commit	2026-12-15	af8925629f162c398e60be9f70d017b7cfc046ad
commit	2026-12-15	d3ad89c427ffa3acf5abf6d8bc5f9cf172eb6748
commit	2026-12-15	af6f71fd1e45327fa65268b4f6023a70cc0aed06
commit	2026-12-15	ee169a7388b791b211fc64985024457d76e5878a
commit	2026-12-15	3b548f0377bca754a9c8aa14fd7f07dae4f53bfb
commit	2026-12-15	52c1103829370937ff77a9fdc4b7bb384e633ea1
commit	2026-12-15	3871c910078701c17f9e429cb772cfd8cd3456cd
commit	2026-12-15	47dcd3ab05d67c6d76730d2b7cab3cdee578f8b1
commit	2026-12-15	935b7628d75f2e575e43b19aa5ab7467f35c515d
commit	2026-12-15	0765c89bc05f189a45493dfc8c016f75739c2bb2
commit	2026-12-15	eac237de74105a6cf796ff23621406c1a1336549
commit	2026-12-15	8f13d5279a887d6f07b5f6a6b53acb1e23e741d0
commit	2026-12-15	4807918d18c6f04b0b06ad06cb540aeb206ebec6
commit	2026-12-15	0aee988381e880ce3f81d3ca9fdfe8566dec1e20
commit	2026-12-15	c62a82b61cf887f623517f642dd4661023aef0bf
commit	2026-12-15	d7072827ed06a4d37752c803e9a370ee80af6e7e
commit	2026-12-15	7371046bb975ca939622c5157ce05ff358c7ab0a
commit	2026-12-15	dccc5b97a69cfe11c2be928d052315031c78bddf
commit	2026-12-15	a32aa8d1f640a99301d3ab558cb15a6fc4c2fc92
commit	2026-12-15	bf6ec0960ab9f40236f8622dcc37687b0a5be26c
commit	2026-12-15	6a03733fed7f4a9c75657ed966d372be63b1d8fa
commit	2026-12-15	f3c9485fbfba59782d89300b9ff9c78ce4ca192c
commit	2026-12-15	45c9c10309379d76def2c75f528d3278ba74c922
commit	2026-12-15	fa268a6aefcbdbd0c764153ab0d35bda54b143c7
commit	2026-12-15	c56a0423718ac2f49fe058123f409a95c5cfb274
commit	2026-12-15	bbd483984a2c7555221dfd9fe8c5a36368bb2d70
commit	2026-12-15	b6158ccc19690084f2f1f68435ec0ff9efb9bd53
commit	2026-12-15	a8c0f9620020a759217b4d75a2114d218cc78c20
commit	2026-12-15	b5e8c6acd8d3fe1f7d1317fb4b996621a36986c0
commit	2026-12-15	9f9dc57d30f9729e56a978e6231ddf8e90391e34
merge	2026-12-16	c50eedd5c402f4c176f8b7f1d6eca1df05c1d04e
commit	2026-12-16	7ccfc64a6ab55c12942ae768e3fc74dae5fb6d04
commit	2026-12-16	b2d3c62d7f04c9bd551cd3b30d60cb652390a0e6
commit	2026-12-16	0893a3e5b1f3726a3c242bd4fd916c7b79d0419e
commit	2026-12-16	47bb81284f11a03f2884b9c591827f50fe7246d7
commit	2026-12-16	909285e20e94b4762b1c66c3102edc1c14c02666
commit	2026-12-16	f803aa4e65fb5b7d2289582d5f7d22fc3c3c7745
commit	2026-12-16	33f525f7ef4493395939328dcbd705b69895e70d
merge	2026-12-16	62ad12f2e56ff21357eb8c36172b94b83c43df0b
commit	2026-12-16	17e3f2a0e7340efdeecf9e7b1a290912238a6310
commit	2026-12-16	a20aabb4641b52d660de31410cd36b8df72a2bf8
commit	2026-12-16	dcf2506e6150cc26d8abbb7cbaab807edf44003e
commit	2026-12-16	cc21a49203e46869d2776389fb1fd360f8acd493
commit	2026-12-16	cdfad557103fe6081936e523b2e1129aeef33257
commit	2026-12-16	e0d79cd240dee36db60f08f740427fa32ef240e5
commit	2026-12-16	66666838c5ef05054096d9aca8b32198c1e2045f
commit	2026-12-16	0fe97d063da4a79e0c6072f75cf6cae91c224b7d
commit	2026-12-16	57bbbfc9ff0641afffffee9163345e47ad9ef760
commit	2026-12-16	d4880aa6171c732b411e28c1fc1658e13cca3d27
commit	2026-12-16	af6b17d7987f691acdb74f564216c88c0a612e41
commit	2026-12-16	f820554325eeb86d56c49700063e9105e5f7d7de
commit	2026-12-16	22ab83bc70961ca0ade5c7a9a5a9480a9de33381
merge	2026-12-16	e4681eb65c2d77077cbfcde338cf6497e06e0dfc
commit	2026-12-16	facf61e8e59679219c521277cab0d4da8ea4afb9
commit	2026-12-16	7fe08c2590936bd709f8f09ebbe97b49fc68c357
commit	2026-12-16	015cbd81dde0a7c6f04c148ccbc228039d2872d9
commit	2026-12-16	97b06cdfcff73809b0815e2a7d26dcccc95be8a9
commit	2026-12-16	123edfbec8c2292f9961893e4148097d84b9acac
commit	2026-12-16	a152281bf2c3617462cf46c4db118242d5d38d9e
commit	2026-12-16	fdbbfa6cd7b368c403b7099278d0ae5cd1574738
commit	2026-12-16	42b43cac13fcf6a1fb925b79720a3bbf9bd811f6
commit	2026-12-16	2f7a9a4f9ab53376856b04b1fa572211daab4730
commit	2026-12-16	5df780ac4262df1467af64b3d963e4b9351178f1
merge	2026-12-16	30d3862f44664f5d85305a29409145b982a031dd
commit	2026-12-16	830edb2f403459a5ad149f343f40db3c580de738
commit	2026-12-16	7ceb1708a8e650b582756c3eb750b13688f97aa5
commit	2026-12-16	4067a3381d79c8cafd81c5fbd76d2b309256b623
commit	2026-12-16	63d8ea02d5f5b3983b8e6e6a27b4d2ad90725861
commit	2026-12-16	214c702eeebeeacfdebd6d959645e9fb86c0974a
commit	2026-12-16	215049ee49686952ff8df039fabe4439f01fc2fc
commit	2026-12-16	f7e1ddf6e879378c6836bcc8a0ba4a42aa3a4e8e
commit	2026-12-16	9a9644b64b2ebcca5118b734325115c874327532
commit	2026-12-16	62c3839c3f874af35f7de2345ca27345b9a94993
commit	2026-12-16	6f800344674dc9593e2070657144a9f63064b07e
commit	2026-12-16	149077e5eb5c4d67b03c480f446ff63ad60a04da
commit	2026-12-16	2b55e642a42487df2a9a79946d4b1a6e0f3c77bb
commit	2026-12-15	71260ebb128495011fce25e1fe4fab695d67a949
merge	2026-12-15	7a155a7a78f6f74280c8dba81fc711845beb71a4
commit	2026-12-15	f77b0c7bbe08acf2a4af087fb410abd76e34a249
commit	2026-12-15	51a19eaa8e1aaf6654d5c6d9526c4c16d1ad3570
commit	2026-12-15	ce5571df60c5115a10258df5154080cc262358fb
commit	2026-12-15	e33f9409d5ac0887c682c769000f48582d9bb0b8
commit	2026-12-15	2e02163c0349952f078c91a069f9a59b4d0fdc5d
commit	2026-12-15	8b60983b1aee40b186215d26a600ec55e1aeab1f
commit	2026-12-15	3d3fbac4b170c81a31b7697eaed679feaca88108
commit	2026-12-15	95f05c394c7e39f631e57a58b701c40f3b0479c8
commit	2026-12-15	37e3c1e8cc8738f123f5c961b54079d8cfe23db3
commit	2026-12-15	4657cd743eeaafae821ad005e54419ad3c24c8a6
commit	2026-12-15	e5230d8a7b4d964a41db1223905bd58a3f9f8bd2
commit	2026-12-15	8a924d70e08786c04f3cda481d727a77bdc13ba7
commit	2026-12-15	011724789327d213537f496cdc067a7a5d2e9286
commit	2026-12-15	e7d7060362d83d38247d8952f3a920e511fe389a
commit	2026-12-15	33ccd28df6c8c42ff1da86e643af890e149e74a8
commit	2026-12-15	622bf4a64fdb9da5457565cb12c951e37961a261
commit	2026-12-15	cd330b6ca7cfd7d531614e0de8ba3c8336c15a8b
commit	2026-12-15	9b9ac4a28310d32308e98df3741c18ddd8195206
commit	2026-12-15	e4344ba3feccf767aa10c3c8d9e0ed56a1ae32c8
commit	2026-12-15	1c29074e890313cc0581140998cae5de227b3ba8
commit	2026-12-15	d31955635555290dc75d9a96bf4fbec7c3282e39
commit	2026-12-15	9def617f9298c4c909957d77833ce79c4dbcf9b4
commit	2026-12-15	a8eb377469f9171af12ff34c82b1ac0c6c9f6da9
commit	2026-12-15	c6af53ed48776b9c368cd7e2f0d120265801bb07
merge	2026-12-15	a65596af3f3e6e511cd691a5dae0441a17602def
commit	2026-12-15	13a85fdd0e110aa23eb8725167ecce72df715293
merge	2026-12-15	a985e5ec306f2b5ff0bc8c9b6e23a0b62700d6f8
commit	2026-12-15	18f47a8b1ea3e94e7b1792cead4ad3760a81fa76
commit	2026-12-15	74eecf0182d004a11fd3c6ce7e252060ca7eef2d
commit	2026-12-15	ee2fe87f2abf64f05946adbf158df1363f85c6dd
commit	2026-12-15	3ba9242f68f89ac6e7660e160201fbf821f60761
commit	2026-12-15	149b407b61516a0fe9c06d0f8c8afa958ec5f109
commit	2026-12-15	f9695a7e1c33fcd272246f489cf4e70df60967a2
merge	2026-12-15	d8539f5c2bf5f708704306d59046372ca5885941
commit	2026-12-15	b0b869d6708afadc00d468c18e094b0faa87beb0
merge	2026-12-15	d7587ae6cc03b532be4292f51f45d083141407a5
commit	2026-12-15	93b75a9ee8c219f1e227747eb8a95a56ba6ec275
commit	2026-12-15	b8d8e4912a0d45c7ddee2cad66b6e12e1dcf27bc
commit	2026-12-15	a6e6a8a9d3110af16e4132856e7a1e01f81ed3e9
merge	2026-12-15	083578726934788a4e773f806c4593703f66013e
commit	2026-12-15	862380d85b8927c1f7e5284b0a3619ce2b0ce5dc
commit	2026-12-15	9da3f7902a4411b878ad1d01e53831efd34c4b1d
commit	2026-12-15	dd672a10f7ee9f978815f69cd1ea29df24a9b1fe
merge	2026-12-15	fdcaa8cbefd0776503c6922294475c0848bc0da1
commit	2026-12-15	182f77eba12f69341d76fa7fcb88504fed74c050
commit	2026-12-15	2b1569d407a7cec599afa07b77798722a8655471
commit	2026-12-15	986d284ac227d36b51734e5af988832a46cf86ce
commit	2026-12-15	7664cfcacc4293466d49810c5195ec7904f4fc4b
commit	2026-12-15	4b955944c6e5d3bf1f34b9f4451ce33b03bc310c
commit	2026-12-15	2f18995b437904f1ad1fc5a95b49eb65cd6f7857
commit	2026-12-15	5998adfa994455965b84fe00e48b401958f57bdd
commit	2026-12-15	3c462d1b13d27030d776227d92c97ebbac79e5a9
commit	2026-12-15	f7054ffb59e95b029d3f46203aa90a47b31936af
merge	2026-12-15	4c668b7f49a1729da3fe415bda3229d4b465d33a
commit	2026-12-15	bd7d8e93e01a45b03397936232970b26a567a477
commit	2026-12-15	340273758382988ade89ab53a7cc47f75d236b45
merge	2026-12-15	a2859dacf2181becde8ecc18b981063db011f587
commit	2026-12-15	6a07efe9d6c4b0c9afd3a6997464c148d71a4179
merge	2026-12-15	ef006a175b83e6850cc4210d849c1ee472638572
commit	2026-12-15	3b381ce7aed8113b6e67fe8a9d4d33148ff7a940
commit	2026-12-15	cb008e5e36df2cfd722b01cba6cc46db3fcfbce3
commit	2026-12-15	3fa3bb25c795eaf45ad561471c5700666480b01d
merge	2026-12-15	0efbb346ee4554ab87d2c613b0378a5f20d987e8
commit	2026-12-15	052e2b282431fc13f1c407b8d6aa7ea61dc5c7ad
commit	2026-12-15	2f725925ba9ec09d12e01335432796963ff16554
commit	2026-12-15	6c2226f24ab3a7353991f8bbb7c9d37ad3db7a3f
commit	2026-12-15	f8b4307833330ea0101b7bd306e7392a1c36dac4
commit	2026-12-15	9883d54ccec0b61de4b82dcfb0dcc1f8c6a660a3
commit	2026-12-15	c0a12f878fb5f3a7c189fe4b801fedd98c681111
commit	2026-12-15	df2586ef359b23ccd9ffa1a6658281050ef2a98a
commit	2026-12-15	04939fb8a01fb40d37956459f3e0df6d2d44e5cb
merge	2026-12-15	cfef641314f22b1791fda387bca1f63f16d58f62
commit	2026-12-15	92b5069c3520da3b0d1c559968a99b591a7c6402
merge	2026-12-15	7afcb198ef3b36d454e31e800d6b670a9aea7c2d
commit	2026-12-15	22bfa5145b891e9078faffa82beae4a8cb9273f3
merge	2026-12-15	32f43355886c91a8dd668b09309bf84bebc93190
commit	2026-12-15	a1ddfaa39ed7fed576622825f256a08cb2d0dcf9
commit	2026-12-15	f40229231485e46a33e398b51734a7b108346f60
merge	2026-12-15	373b3adc2d0a704a9379b12e4f4e7dda0eebdd4b
commit	2026-12-15	67e7e61903a6e8af078053f28bb155d72044ac58
merge	2026-12-15	c89ce4b3a3629a96ac8d772d9579d995202d60b0
commit	2026-12-15	888df67c6f0341f16daeeeb28115308b6f0894ca
merge	2026-12-15	d95fcd48d6d9ae1dde16681cf7cbe7a6a97eb319
commit	2026-12-15	701be451a966eac50d7e6f48823b82115d081186
commit	2026-12-15	e35b33f998c34cfc05471ecae2f07a7857f23bfd
commit	2026-12-15	a1b68652325c3450c562ced5ff59e408413a81b8
commit	2026-12-15	e12fb894f0e2e1c4caf95a3d0657f36480cb7f9b
commit	2026-12-16	4ce7f79d052352830eccee9bf063155cd41b4482
commit	2026-12-16	2a48430f237ee0b860c4545af3d841016b94d5ae
commit	2026-12-16	d9a1cad79c6df29c1cdedf40fe496e60c6686146
commit	2026-12-16	1b07c229899fe9300fd7c46b97cff6055b160976
commit	2026-12-16	875391d79790a7fbe120bc4b59b6c5bd82e7b2a4
commit	2026-12-16	c931988b146b42c46fcb55738d24fbf65074776a
commit	2026-12-16	dc13562029f46bfc0826c785882302bbaede5143
commit	2026-12-16	89704248dd7c522a639738b20b69bbf7838979e8
commit	2026-12-16	9f4a5742e0d7d75e089a16b973aa6cd8b68cd469
commit	2026-12-16	95058d222e967b39d4ef804b94cd698e5eb85245
commit	2026-12-16	b147579a3af483beaa878cac6f8961930ba96e6a
commit	2026-12-16	c02fd96a69692253281295f79ee95eb50415b3c6
commit	2026-12-16	85a5cb2ea560a300822bdb95f4223348271a74a0
commit	2026-12-16	6222c79188e193674f84923c6f49ae71f4adf6a1
commit	2026-12-16	dc6d82cd3d7c8ab0d17a76cec2af97bd3cb698d7
commit	2026-12-16	67e5798b80dbe8818c88aaddc314289e546e57ed
commit	2026-12-16	8ec559c8fbb656a303de4befc04ce18ff734f790
commit	2026-12-15	dbd5dda179880901722a64050b320d66021404ae
commit	2026-12-15	823b9733861b44c7dbc7099350cfa2e6ecddf7d6
commit	2026-12-15	f355475342755fd90610ae54411b29ba9edecbf0
commit	2026-12-15	edee193321f2835a9a169b82e0b2e6e0fe5eebe0
commit	2026-12-15	2e202743f382369564351a01f728ab865f1417a7
commit	2026-12-15	f84dbfd7c6c2c6fe13fbf49d46aa9178edbd354d
commit	2026-12-15	e6f46badc8bd2b7f1baa5576674d558f0f8d41da
commit	2026-12-15	136272cd96db83e6eaa71951058e9ca433606a59
commit	2026-12-15	d6810fb59f634fc7ee33b52a4bd802f5c2135569
commit	2026-12-15	4cc6578b9b5b438c4d2207f16a5be76b92760962
commit	2026-12-15	1289b2f6d8139e7c53421cb6a1b7f6a2709f4aad
commit	2026-12-15	9b563448ba303118ecbcd7f0d3cd03baa5372f97
commit	2026-12-15	f6aa4417edebf6780490fb7ed88815907a20f093
commit	2026-12-15	4b0ce5692194c33caea5839e436b709e64ffb291
commit	2026-12-15	0a430a891878eb113b299ee67597ce1dfeabce45
commit	2026-12-15	b810211e7d6c6432e8e356750710b89c57a280b1
commit	2026-12-15	59aa82ecfaf1963e310f98696f4129178955ddee
commit	2026-12-15	a833bb49fb55c8c50107f93e5b7409db0f776935
commit	2026-12-15	743a8395b39bafdfe0baf42a5f239c92b68c61a5
commit	2026-12-15	b15da3d05b8d91a45da4fe3676a6b92bc5686e1c
commit	2026-12-15	f46fe9682c867eda5276285fad24a8954088b75b
commit	2026-12-15	0d12d925ae93825c57d2dd46997afd95f070758f
commit	2026-12-15	3c8712082a8aad42f4b3b4ce4bfcf6a0df484e26
commit	2026-12-14	9ceac174de081dfd3e0f22edac3a5b81bd512911
commit	2026-12-14	8c3a429bbf26d78be5a9778b4f9668d410ab407a
commit	2026-12-14	1ad3474fe7628929d1e372be8c474f1b1d7d88c6
commit	2026-12-14	03e97a5c4b6b693eb239eafcd0c64720337c7e61
commit	2026-12-14	56167a440639d37307c02da3b88c2c1667a09141
commit	2026-12-14	100baa2849e58a7e80328b9770571bdc4281cb60
commit	2026-12-14	2fc08f6930adb47b57d8d69961f037e5aa57322e
commit	2026-12-14	7e50593491e359eb43ec85922aab31c677476f56
commit	2026-12-14	d9c6aa99af9be4f4db28e954fdc1b09109e07803
commit	2026-12-14	c7b846a993a3703e564ef2a97299d879d0af8d84
commit	2026-12-14	f3961c56e3b49cabe84f29bd321a20136abeacb9
commit	2026-12-14	ba168648cfe9dbfe5444f770b5e2d01c0a0ff1bd
merge	2026-12-14	e9d0858db370141142cbad3f18e74da68a6a774f
commit	2026-12-14	1bbbd62c6702a3b11ae939ba708ae3a2134e70fc
commit	2026-12-14	9a6548ea4e70be40a3181766b5f435714894fa06
commit	2026-12-14	af2e46d067dd7f7873457e2eb90c0cd4931e5636
commit	2026-12-14	e718f84be240aa8155627f5f615556c4f0fdedcb
commit	2026-12-14	c581027fb4439fd781af58c37f9a294131bdce57
commit	2026-12-14	cef6a282935d629b27fb62a63e7125a70246e98e
commit	2026-12-14	d32201742a670d728123a32394b7deb44b65acbc
commit	2026-12-14	61585747ec9af125fbdb5716a4c0f4dbc59113b7
commit	2026-12-14	d9411966d78862eab6a8c7173342545978e2cfa7
commit	2026-12-14	75e343593a01826a713497249143d36eff212607
commit	2026-12-14	4c791bdd3475c727ee1ef914c11d1138d1881a58
commit	2026-12-14	fb494a32e147763fa209790e60054b15f2ff3126
commit	2026-12-14	e47d5c8b4cb5ba6325fb7fe37d2b9ddc888dc95c
commit	2026-12-14	2cdc6c7060dca3dff5635471330a66ca89cb1c76
commit	2026-12-14	1f95afb642947ea0ae2d009ef485cf0c0d2906bc
commit	2026-12-14	62f6d733d1642a035df070546f848f3d04af87e4
commit	2026-12-14	678b178f778df7744c51e62ca731555cac25d20a
commit	2026-12-14	e8331f60bf073889e7e5c7e4c9db9741bdd7a9d2
commit	2026-12-13	44c5df68e07a292fa0b9750b4e4b90b0a8a465e9
commit	2026-12-13	391d1393dc5fb0feffed1f1f85d0661fbc49348b
commit	2026-12-13	a03b37d13191aec119c31fb9e383c45951013ca8
commit	2026-12-13	78b06d2cb4df7e119c1c2bedc76bb9b2f816647a
commit	2026-12-13	05bcf3538d2aeda3ba7bee88011cf1dc1a793d92
commit	2026-12-13	d718a75187c8bd9b49794d8b30c7e95253410f18
commit	2026-12-13	b0ce7e51ceabafda282bffae4f0a2761c32594c4
commit	2026-12-13	600d4aee52e033e0af9435c56f2cc97b93871f23
commit	2026-12-13	23fc293a51570e82132e4e224c5cd65bc9a7161a
commit	2026-12-13	09aba5b3e9026cc669c4b069ebb47241cc8bae24
commit	2026-12-13	aaacd8d3e477294c227ec1626dd78aa685b94aab
commit	2026-12-13	6127fdc3a4d2425bdbe1161270f93168fde44823
commit	2026-12-13	35e26b37d9c432df84f96ceec3eb4cd47b615fa2
commit	2026-12-13	36cceb49937c8f385f70993a06ebc8c8c6a77199
commit	2026-12-13	e8e29df4154ea908eecdfaa4bc9fe17308af6659
commit	2026-12-13	82c370a80b1a63ec85406959fd1c638afa4d9116
commit	2026-12-13	06022a1dbe9248e56d682fbf3ed5702352785e72
commit	2026-12-13	32381a2ded35cc0dc9a6247d52d86f4660ee029c
commit	2026-12-13	b29e4ec46d68f5db15fb3d6351c8e23426f72cd7
commit	2026-12-13	516c518f71a66290578de6ee72ce6b6c87913c6f
commit	2026-12-13	3edb8426a93c84be7bff5aa78c231d2bfaf221d8
commit	2026-12-13	d93db9b5007f30db71b5173359e6c693e5cfb62c
commit	2026-12-13	91a1a8beca38e661f0ac0df62f34df44fd316163
commit	2026-12-13	33f6dd53e2fcdf4fcaa4eb9cd8a676ca4daada15
commit	2026-12-13	df2117a64b733cc48d9bfc2c5150d857f9e96305
commit	2026-12-13	57e8c868ce2d4a192dec41dae542e9929ac6ff31
commit	2026-12-13	df2daa4677182dd4beefbb9f2b4803c0a17a6fa2
commit	2026-12-13	0a33e7ee03192695453dca2b5ba6a98d9d72c194
commit	2026-12-13	b0a3c78b4e9bee592b1d99a259e02fb035680fab
commit	2026-12-13	4ed11202e62b2e08c89971ee7035031893e0496f
commit	2026-12-13	34d9f85e00be196ca66497a8b961dc975d1b75a1
commit	2026-12-13	4e7dee3bdb457142bcd8944b8cdfb502051f9d4e
commit	2026-12-13	7eb9a75f3a3920e88661dc0323d9d34c9e14b99c
commit	2026-12-13	bb1641818aebcbdef8460292517545aa5f2254f7
commit	2026-12-13	963c798bd3b83d6638ed507b9986c617a7b9fc11
commit	2026-12-13	ca9fea8687765ccc8250f39d89b4ad05e6eaa6fd
commit	2026-12-13	47148a6f06b7d33193974685c6926192cefbca2b
commit	2026-12-13	ac46e4cb3325a8b8c9288920cb591ecd4a9cb7ad
commit	2026-12-13	86b76c4fc6d25b9cab4eb5f5a556a9e7a78ad192
commit	2026-12-13	84c88ee7843b05358ae34d2c9b76c1b595fbf7eb
commit	2026-12-13	b514543706c0745efa8d7420406bc84eeb1f1a0a
commit	2026-12-13	fd3485f787fc5f832829104d057b34b824b1c2b3
commit	2026-12-13	b2ef4f10b719d74b7a0b9c92877fa985ec243016
commit	2026-12-13	eb219f19f32671937fa90a2b401a96b882bb4da7
commit	2026-12-13	f2e20b715cacf6b2decfafe0a636e3f6af6fd3d2
commit	2026-12-13	f53603552b42b04181fee80bcd7fc49700493f40
commit	2026-12-13	a5f0af2823661b2949f0a32c2e548ca7ba494395
commit	2026-12-13	71eb0584b04af3747e70a97cd88be16b54819c35
commit	2026-12-13	787faf5877f6f73b9065fd0aa742e9e2728ade2b
commit	2026-12-13	7fa7005b7ac9aec00c99dc693f106e3702a6053b
commit	2026-12-13	65df4a620d8311e3acbe216322c64db31ca8b589
commit	2026-12-13	370e88275d59779714570e2215c70f20f0862ce2
commit	2026-12-13	ad304528cc90668ca20ee69d846e3b51ee70c9ed
commit	2026-12-13	18448cee7a670a3dce5ee8e434b09aed106cb8fd
commit	2026-12-13	8de5fceb3b75c2917fa088a1dce477f0040ef62c
commit	2026-12-13	0792af597a0fbf198eecddb0299c778cb10906e7
commit	2026-12-13	96fba3e969956aca81ca42c9fbba2bb1068a38ab
commit	2026-12-13	8631ea8e67d9219fcc4f890c7c21cc71ba54660d
commit	2026-12-13	4a4d62a02d8afc6a01703e022ff94076e1b5228a
commit	2026-12-13	cc9bfd7c9b5f05498043072271e64243a6f2c6f5
commit	2026-12-13	7b6b65ef37166baf58ff012b50ee672f360beea4
commit	2026-12-13	176c6a9d34ca95598794bfcaaac57cb206535251
commit	2026-12-11	2603383f1827a492f97df18e4a2e2cdd80ecaf24
commit	2026-12-10	876715b1c4426714d435cf4b5d4b65e240c8ecb4
commit	2026-12-10	dbebd74343aabe4cb224e316c00c2ddc0287b34d
commit	2026-12-10	4ab8f037efc0b71a7497f3b832b443b504c800e5
commit	2026-12-10	72d97e6c59ec38a241ba121236c152cb6a119c4c
commit	2026-12-10	9fe4232e6ba9b862516a72aabb64604547e770fb
commit	2026-12-10	c806fec11bbc077c31168c8675ccdc6177f7e549
commit	2026-12-10	1cfd5707adc431b1e562be3d95f7d7e0cb4354d3
commit	2026-12-10	7dde457fe001a8add964d80d968de30da9597f3b
commit	2026-12-10	50a628ca710d172812e912c6739b2d080d3c5dcf
commit	2026-12-10	2b4cda0a994e08401c2eb9bd75a1b5ea441d6420
commit	2026-12-10	c13eb0626c0c5964a57737c60872ddbb36b97298
commit	2026-12-10	24e39f7dd9fa131d302319b2f8b56418af65cec2
merge	2026-12-10	4fb8336b4f6fffdf1387cca7ea54378c0e22f325
commit	2026-12-10	dc6de9c111241373ae17c89476efb9378148aff0
commit	2026-12-10	8872a71d32b4179201f9751324515c745275be1c
commit	2026-12-09	e70615b7bcae65b4f627131c8eed219f5c8dad1b
commit	2026-12-09	7368f76dde0e76622d8fb6493262907887cc98eb
merge	2026-12-12	16eaef8ef2135e1a6c0e44414ed26aafdb50aa8e
commit	2026-12-12	925c5f983aad6b73160fb90fa7ea564ff92b5425
commit	2026-12-12	b25b9e4bed4a5771d9f0a51f422a5c023e705ff1
merge	2026-12-12	9ef056322d4e2af8a8c105520a68205e489dc8c8
commit	2026-12-12	80ce95300c0376cb2921b43f3b20a32050e26389
merge	2026-12-12	0a0015b636418c301d58bd90b10b701068695a3f
commit	2026-12-12	5e0bea89e55d1e7d441ab5e733f08f304a3f5eb9
merge	2026-12-12	2807417576a20879a08c6f8ea584075d5c727e6e
commit	2026-12-12	af5557270c03ddbf95e96b083465220969dac895
commit	2026-12-12	bb0943c8ad97043ce8865b242cc12d6b09465405
commit	2026-12-12	341167ff86c9b946cd5a985b171e4288e31a7248
commit	2026-12-12	775808cfb57288bca9415b92b8f05a7bccf3c152
commit	2026-12-12	b5ea8f79400543905c42c90555dfbf6e77c7951b
commit	2026-12-12	d195f1ccf6ea44971211fa54d76031bce88b5939
merge	2026-12-12	66c4b05134c5dd16b7a4c30318d4dcff7f62f843
commit	2026-12-12	1917e00422d6adf8817156c6da6c783c64e00df0
commit	2026-12-11	c511b9805644d7070424e620361975596d9e9c3d
commit	2026-12-11	5cdb17a7b16aa067b7083526de9510289d1cde6b
commit	2026-12-11	96feab9d714cdcf349d3faa05c468b782f9ffdb6
commit	2026-12-11	627a17eba4574293df42fd2e4c2f44db4a815a35
merge	2026-12-11	0002287d3e6d757b8efb19b12093aed7035202ff
commit	2026-12-11	1fce7ffe1ba01250998a125659de185067737b8e
commit	2026-12-11	5fb4d8dd5d855804662d180c8a1819e863668cf6
merge	2026-12-11	629f8a6aef6189109865bf310929a41a46b6f5ed
commit	2026-12-11	69dfc6edda630e6622037dcf4209e1f01dd56a75
merge	2026-12-11	fe46ee15fff4eb9a357b87c808fb2c8f76388490
commit	2026-12-11	af2ac94fdf0494e87b64bf3535538e1522919634
merge	2026-12-11	3c470d38a58fec6bd1dd289a694fc8298a6bccf0
commit	2026-12-11	105764e22f7bc651bcc75682d8dc6f96cab5e3a7
merge	2026-12-11	9ff4e3a22597c4d523be66557d7e290ac07ef53f
commit	2026-12-10	b8c2e03472cd827c8011dc0277d8b439a6f89b56
commit	2026-12-10	cc71deeecb84ceff0700b0eaae400bbfe5824bb9
commit	2026-12-10	e3691423edcc5abee8ec9f406b65cbabf09ec097
commit	2026-12-10	0ea2e08a4381be7fca7c015c5d3e9b87877aad7c
commit	2026-12-10	0866ef70d7b989abeffc7af3bdc4e5a86a7dd73d
commit	2026-12-10	b6522ca33cf9bc8345c4032f50f95c4ef1dba9f5
commit	2026-12-10	34747b1ab1b3874dbba3a0d5e438a65ae7d16712
merge	2026-12-11	4404f1aa10ce2aaaff1f9c1bc8344df479389873
commit	2026-12-11	4d3ccfe2633a31dbe914dfd46f0d3f409a67d3e2
merge	2026-12-11	8f350641be66163ba20e2fda824e3a9454c9fa20
commit	2026-12-11	468ef5d03cff1986ad1382c8d025f92557220a45
merge	2026-12-11	1836ac8080d737459974f8aea4c5dbc16ffa9bdd
commit	2026-12-11	5ce70769b5cd0679cb76ad45be5473feae15d97a
commit	2026-12-11	6991b3a9ef3322095ca3440209a68cf96e7ec1e2
commit	2026-12-11	8a879561fe02d20fefbc6365b0cb31617e21abef
commit	2026-12-11	58ca763c1f6d2c22c1db65ad9eb5882a9994e502
commit	2026-12-11	d98d48237b4321c1eff3740bfac78623c29fcd8a
commit	2026-12-11	b20f95ec853d75148045bef6abf4df37da5dff06
commit	2026-12-11	57552003e706a93b4a07544b161e2b104ca2db42
commit	2026-12-11	af5f3142c36a444889ab1828644878ef2ba3b984
commit	2026-12-11	63ff141c7d983fd7ac84c726ea119cfc35757362
commit	2026-12-11	d0f4ef3fb304f69047f815a732d39ceabdb58812
commit	2026-12-11	792324eb146587772548c7966443d78ada1cd715
commit	2026-12-11	c641701f9941c2979269e9ed0fb5c96c03155170
commit	2026-12-11	122ecfe19abadb9f9e3ce1637dafd76ad365727e
commit	2026-12-11	86856247e307e361744008b03784382b933fb7ce
commit	2026-12-11	c0dce7de846109bb575e164cdaad104d3cdae73c
commit	2026-12-11	896cd960d10c412ea804bf8a37ffbfe1d0c101e0
commit	2026-12-11	dc8736d782953699f822690b11c56d68531f703b
commit	2026-12-11	d82b675497352dc7135ed8c94e39b3b400004a85
commit	2026-12-11	9a544f8521de7df1cd5e33707c8732ebf8818c44
commit	2026-12-11	38d4d1eece4d4bd1128360c301ad05bd4911ec7b
commit	2026-12-11	2486a5a16e853dfb5de1815508236c0a5ceb2803
commit	2026-12-11	27980e218b642dbc2ab3a5dfd2d54a486316c7f9
commit	2026-12-11	3e34b28bf55761bb12948856925434484f95df8a
commit	2026-12-11	3ac59e6fae49f4962bb5c3eb836060787df17a1b
commit	2026-12-11	9a3cdd0961468b1e75d7029f52314baa04487518
commit	2026-12-11	3d161dc62e61bc5cd544a97fc8b3cbc07d4c9f32
commit	2026-12-11	71aa18e29c9b9dfa0630374eea4d2ad4461b2b0c
commit	2026-12-11	fe7b49542132ef62c9891d6d04ef6673996442d5
commit	2026-12-11	e1a14df251e3e3e10169cfc2dc2c2d2d161b30e2
commit	2026-12-11	7099e358f93ee163ee2d55946e4a314d0cbc297f
commit	2026-12-11	26aee50d9d88e870d39d37bea6487ef471ae1a2a
commit	2026-12-11	e9120bd1b9eef4bf71f59f59c8385dfce73a08c6
commit	2026-12-10	786e2e674bd16c2cd9c74afb66216b9965430787
commit	2026-12-09	9ce3eda78b5ec3e774b0f1e65355d1cd3a036a01
commit	2026-12-09	9e48cb0f9ecc363b539ae6ff59c355e38310765e
commit	2026-12-09	3d72949e6eafe1d7531a3ead9df5581246b45128
commit	2026-12-09	3bc1273a2a793ea5667a86bb3a1cbcb77a2b9c1a
commit	2026-12-09	81ddfbc168552eb9c92985b38c65ed5ece5b1d89
commit	2026-12-09	b1d05293889dade6f12da74c7618917f25743336
commit	2026-12-09	109b1807767489c1da976f05cd8173317cf160ee
commit	2026-12-09	d46b7f6bc01ce7a34b15ca4979ebdaf43bca68f3
commit	2026-12-09	d6374e1a6f44425b5fbb9835cfe0ae60ba19d92d
commit	2026-12-09	49376007c8d46eaf7ded3e26efd9d1fde72a695c
commit	2026-12-09	9ca6d6b4344bc10a5cd7d8b1059bfa34eec8f45f
commit	2026-12-09	333499a075858bc69f798e1642ed6fa9bf221e80
commit	2026-12-09	2d51426307bf091fa5b62ea4f2a62fa108523df6
commit	2026-12-09	835e903797e7e2d220fc5025303d285fab995241
commit	2026-12-09	8d4f7968c197cdf257ae0364e0633c9a7044bc1a
commit	2026-12-09	7c2eb0b577f0e7453a57bf6351a14e1e35f562b4
```
