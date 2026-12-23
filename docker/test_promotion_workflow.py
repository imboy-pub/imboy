#!/usr/bin/env python3
"""Workflow contract tests for the protected four-image promotion job."""
from pathlib import Path
import re
import unittest

ROOT = Path(__file__).resolve().parents[1]

class PromotionWorkflowTest(unittest.TestCase):
    def setUp(self):
        self.workflow = (ROOT / '.github/workflows/promote-four-images.yml').read_text(encoding='utf-8')

    def artifact_action_index(self, workflow, action, start=0):
        # 2026-12-23 security greenup (#308): actions are pinned to commit SHAs
        # with the release tag kept as a trailing comment. The contract still
        # demands a *versioned* reference — now SHA + readable tag comment,
        # which is strictly stronger than a mutable tag alone.
        match = re.search(
            rf"(?m)^      - uses: actions/{re.escape(action)}"
            rf"@[0-9a-f]{{40}} # v[1-9][0-9]*(?:\.[0-9]+)*$",
            workflow[start:],
        )
        self.assertIsNotNone(match, f'Expected a versioned actions/{action} step')
        return start + match.start()

    def test_skopeo_is_installed_before_registry_copy(self):
        install = self.workflow.index('      - name: Install Skopeo for digest-preserving Docker Hub copy')
        publish = self.workflow.index('      - name: Copy four approved GHCR release tags to Docker Hub')
        self.assertLess(install, publish)
        self.assertIn('sudo apt-get install --yes skopeo', self.workflow[install:publish])
        self.assertIn('skopeo --version', self.workflow[install:publish])

    def test_production_promotion_remains_manual_and_environment_gated(self):
        self.assertIn('  workflow_dispatch:', self.workflow)
        self.assertIn('    environment: dockerhub-production', self.workflow)

    def test_registry_cli_argument_order_matches_the_release_scripts(self):
        promote = self.workflow.split('      - name: Promote accepted GHCR digests to immutable release tags', 1)[1]
        promote = promote.split('      - name: Copy four approved GHCR release tags to Docker Hub', 1)[0]
        self.assertIn('release_promote.sh --apply "$VERSION" "$BACKEND_REF" "$ADMIN_REF" "$WIDGET_REF" "$PG18_REF"', promote)
        publish = self.workflow.split('      - name: Copy four approved GHCR release tags to Docker Hub', 1)[1]
        publish = publish.split('      - name: Verify four GHCR and Docker Hub digests', 1)[0]
        self.assertIn('build_images.sh publish --apply "$VERSION" "$BACKEND_REF" "$PG18_REF" "$ADMIN_REF" "$WIDGET_REF"', publish)

    def test_evidence_validation_precedes_any_registry_write(self):
        extract = self.workflow.index('      - name: Safely extract and validate evidence bundle structure')
        promote = self.workflow.index('      - name: Promote accepted GHCR digests to immutable release tags')
        publish = self.workflow.index('      - name: Copy four approved GHCR release tags to Docker Hub')
        self.assertLess(extract, promote)
        self.assertLess(promote, publish)
        evidence_step = self.workflow[extract:promote]
        promotion_step = self.workflow[promote:publish]
        self.assertIn('echo "file=$evidence_file" >> "$GITHUB_OUTPUT"', evidence_step)
        self.assertIn('IMBOY_RELEASE_EVIDENCE_FILE: ${{ steps.evidence.outputs.file }}', promotion_step)

    def test_all_four_digest_refs_are_validated_before_evidence_or_registry_access(self):
        validate = self.workflow.index('      - name: Validate immutable inputs and release tag')
        download = self.workflow.index('      - name: Download operator-reviewed evidence bundle from GitHub Release')
        ghcr_login = self.workflow.index('      - name: Login to GHCR')
        dockerhub_login = self.workflow.index('      - name: Login to Docker Hub')
        self.assertLess(validate, download)
        self.assertLess(validate, ghcr_login)
        self.assertLess(validate, dockerhub_login)
        block = self.workflow[validate:download]
        expected = (('BACKEND_REF', 'imboy-backend'), ('ADMIN_REF', 'imboy-admin'),
                    ('WIDGET_REF', 'imboy-widget'), ('PG18_REF', 'imboy-pg18'))
        for variable, image in expected:
            self.assertIn(variable + ': ${{ inputs.' + variable.lower() + ' }}', block)
            line = next(line for line in block.splitlines() if variable in line and '@sha256:' in line)
            self.assertIn('ghcr', line)
            self.assertIn('imboy-pub/' + image + '@sha256:[0-9a-f]{64}', line)

    def test_evidence_asset_name_is_version_scoped_and_downloaded_before_registry_login(self):
        download = self.workflow.index('      - name: Download operator-reviewed evidence bundle from GitHub Release')
        extract = self.workflow.index('      - name: Safely extract and validate evidence bundle structure')
        login = self.workflow.index('      - name: Login to GHCR')
        block = self.workflow[download:extract]
        self.assertLess(download, extract)
        self.assertLess(extract, login)
        self.assertIn('imboy-release-evidence-$VERSION.tar.gz', block)
        self.assertIn('gh release download "v$VERSION"', block)

    def test_dockerhub_credentials_are_loaded_only_after_ghcr_evidence_gated_promotion(self):
        ghcr_login = self.workflow.index('      - name: Login to GHCR')
        promotion = self.workflow.index('      - name: Promote accepted GHCR digests to immutable release tags')
        dockerhub_login = self.workflow.index('      - name: Login to Docker Hub')
        copy = self.workflow.index('      - name: Copy four approved GHCR release tags to Docker Hub')
        self.assertLess(ghcr_login, promotion)
        self.assertLess(promotion, dockerhub_login)
        self.assertLess(dockerhub_login, copy)

    def test_release_evidence_is_validated_before_any_registry_credentials_load(self):
        evidence = self.workflow.index('      - name: Validate release evidence before loading registry credentials')
        ghcr_login = self.workflow.index('      - name: Login to GHCR')
        dockerhub_login = self.workflow.index('      - name: Login to Docker Hub')
        promote = self.workflow.index('      - name: Promote accepted GHCR digests to immutable release tags')
        self.assertLess(evidence, ghcr_login)
        self.assertLess(evidence, dockerhub_login)
        self.assertLess(ghcr_login, promote)
        block = self.workflow[evidence:ghcr_login]
        self.assertIn('validate_release_evidence.py', block)
        self.assertIn('IMBOY_RELEASE_EVIDENCE_FILE: ${{ steps.evidence.outputs.file }}', block)
        self.assertIn('"$BACKEND_REF" "$ADMIN_REF" "$WIDGET_REF" "$PG18_REF"', block)

    def test_production_write_requires_explicit_yes_confirmation_defaulting_to_no(self):
        self.assertIn('      confirm_production:', self.workflow)
        self.assertIn('        default: NO', self.workflow)
        self.assertIn('          - YES', self.workflow)
        validation = self.workflow.split('      - name: Validate immutable inputs and release tag', 1)[1]
        validation = validation.split('      - name: Download operator-reviewed evidence bundle', 1)[0]
        self.assertIn('CONFIRM_PRODUCTION: ${{ inputs.confirm_production }}', validation)
        self.assertIn('[[ "$CONFIRM_PRODUCTION" = YES ]]', validation)

    def test_final_platform_verification_precedes_digest_receipt_generation(self):
        platforms = self.workflow.index('      - name: Verify AMD64 and ARM64 in all eight registry manifests')
        receipt = self.workflow.index('      - name: Verify four GHCR and Docker Hub digests and create receipt')
        upload = self.artifact_action_index(self.workflow, 'upload-artifact', receipt)
        self.assertLess(platforms, receipt)
        self.assertLess(receipt, upload)
        self.assertIn('verify_registry_platforms.py', self.workflow[platforms:receipt])
        self.assertIn('verify_dual_registry.sh', self.workflow[receipt:upload])

    def test_both_machine_readable_receipts_are_uploaded_as_one_audit_artifact(self):
        cross_check = self.workflow.index('      - name: Cross-validate both release receipts')
        upload = self.artifact_action_index(self.workflow, 'upload-artifact', cross_check)
        publish_summary = self.workflow.index('      - name: Publish receipt summary')
        block = self.workflow[upload:publish_summary]
        self.assertIn('dual-registry-receipt.json', block)
        self.assertIn('registry-platform-receipt.json', block)
        self.assertIn('if-no-files-found: error', block)

    def test_untrusted_version_is_not_interpolated_directly_into_shell_run(self):
        for line in self.workflow.splitlines():
            if line.lstrip().startswith('run:'):
                self.assertNotIn('${{ inputs.version }}', line)
        platform_step = self.workflow.split('      - name: Verify AMD64 and ARM64 in all eight registry manifests', 1)[1]
        platform_step = platform_step.split('      - name: Verify four GHCR and Docker Hub digests', 1)[0]
        self.assertIn('VERSION: ${{ inputs.version }}', platform_step)
        self.assertIn('verify_registry_platforms.py "$VERSION"', platform_step)

    def test_receipt_cross_validation_precedes_artifact_upload(self):
        cross_check = self.workflow.index('      - name: Cross-validate both release receipts')
        upload = self.artifact_action_index(self.workflow, 'upload-artifact', cross_check)
        self.assertLess(cross_check, upload)
        block = self.workflow[cross_check:upload]
        self.assertIn('verify_release_receipts.py', block)
        self.assertIn('IMBOY_DUAL_REGISTRY_RECEIPT:', block)
        self.assertIn('IMBOY_REGISTRY_PLATFORM_RECEIPT:', block)

    def test_registry_write_permissions_are_isolated_to_approval_gated_job(self):
        self.assertIn('permissions:\n  contents: read', self.workflow)
        self.assertNotIn('permissions:\n  contents: read\n  packages: write', self.workflow)
        validate = self.workflow.split('  validate:', 1)[1].split('  promote:', 1)[0]
        promote = self.workflow.split('  promote:', 1)[1]
        self.assertIn('permissions:\n      contents: read', validate)
        self.assertNotIn('packages: write', validate)
        self.assertIn('needs: validate', promote)
        self.assertIn('packages: write', promote)
        self.assertIn('environment: dockerhub-production', promote)
        self.artifact_action_index(validate, 'upload-artifact')
        self.artifact_action_index(promote, 'download-artifact')

    def test_read_only_preflight_has_no_registry_secrets_or_login_actions(self):
        validate = self.workflow.split('  validate:', 1)[1].split('  promote:', 1)[0]
        self.assertNotIn('secrets.', validate)
        self.assertNotIn('docker/login-action', validate)
        self.assertNotIn('packages: write', validate)
        self.assertLess(validate.index('validate_release_evidence.py'), self.artifact_action_index(validate, 'upload-artifact'))

    def test_protected_environment_is_declared_before_registry_credentials_are_loaded(self):
        promote = self.workflow.split('  promote:', 1)[1]
        environment = promote.index('environment: dockerhub-production')
        ghcr_credentials = promote.index('password: ${{ secrets.GITHUB_TOKEN }}')
        dockerhub_credentials = promote.index('password: ${{ secrets.DOCKERHUB_TOKEN }}')
        self.assertLess(environment, ghcr_credentials)
        self.assertLess(environment, dockerhub_credentials)
        self.assertLess(promote.index('needs: validate') if 'needs: validate' in promote else 0, environment)

    def test_validated_evidence_handoff_survives_production_approval_window(self):
        validate = self.workflow.split('  validate:', 1)[1].split('  promote:', 1)[0]
        promote = self.workflow.split('  promote:', 1)[1]
        self.assertIn('retention-days: 7', validate)
        self.assertIn('name: public-validated-release-evidence-${{ inputs.version }}', validate)
        self.assertIn('name: public-validated-release-evidence-${{ inputs.version }}', promote)
        self.artifact_action_index(promote, 'download-artifact')
        self.assertIn('environment: dockerhub-production', promote)

    def test_promotion_script_revalidates_evidence_before_registry_reads_or_writes(self):
        promoter = (ROOT / 'scripts/release/release_promote.sh').read_text(encoding='utf-8')
        apply_guard = promoter.index('if [[ "$apply" = true ]]; then')
        evidence_check = promoter.index('validation/validate_release_evidence.py')
        temp_setup = promoter.index('tmp="$(mktemp -d)"')
        source_lookup = promoter.index('source_digest="$(docker buildx imagetools inspect')
        first_write = promoter.index('docker buildx imagetools create')
        self.assertLess(apply_guard, evidence_check)
        self.assertLess(evidence_check, temp_setup)
        self.assertLess(temp_setup, source_lookup)
        self.assertLess(source_lookup, first_write)
        self.assertIn('IMBOY_RELEASE_EVIDENCE_FILE', promoter)

    def test_evidence_handoff_hash_manifest_is_created_and_verified_before_registry_login(self):
        validate = self.workflow.split('  validate:', 1)[1].split('  promote:', 1)[0]
        promote = self.workflow.split('  promote:', 1)[1]
        self.assertIn('find . -type f ! -name handoff.sha256 -print0 | sort -z | xargs -0 sha256sum > handoff.sha256', validate)
        integrity = promote.index('Verify validated evidence handoff integrity')
        locate = promote.index('Locate validated release evidence')
        ghcr_login = promote.index('Login to GHCR')
        self.assertLess(integrity, locate)
        self.assertLess(locate, ghcr_login)
        self.assertIn('sha256sum --check --strict handoff.sha256', promote[integrity:locate])

if __name__ == '__main__':
    unittest.main(verbosity=2)
