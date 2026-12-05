from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/release.yml"

class ReleaseWorkflowDispatchTest(unittest.TestCase):
    def test_tag_push_and_manual_dispatch_are_both_supported(self):
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertIn("  push:\n    tags:\n      - 'v*'", text)
        self.assertIn("  workflow_dispatch:", text)
        self.assertIn("admin_repo_ref:", text)
        self.assertIn("required: true", text)
        self.assertIn("type: string", text)

    def test_manual_dispatch_requires_release_tag_and_admin_sha(self):
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertIn("release_tag:", text)
        self.assertIn("admin_repo_ref:", text)
        self.assertIn("RELEASE_TAG: ${{ inputs.release_tag || github.ref_name }}", text)
        self.assertIn('bash scripts/release/release_version.sh "${RELEASE_TAG}"', text)

    def test_manual_dispatch_checks_out_immutable_release_tag_commit(self):
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertIn("ref: ${{ inputs.release_tag || github.sha }}", text)
        self.assertGreaterEqual(text.count("ref: ${{ needs.release-contract.outputs.IMBOY_GIT_SHA }}"), 3)
        self.assertIn("ref: ${{ needs.build-candidate.outputs.IMBOY_GIT_SHA }}", text)
    def test_manual_frontend_sha_is_explicit_and_still_lineage_checked(self):
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertIn("FRONTEND_SHA: ${{ inputs.admin_repo_ref || vars.ADMIN_REPO_REF }}", text)
        self.assertIn("[[ \"$FRONTEND_SHA\" =~ ^[0-9a-f]{40}$ ]]", text)
        self.assertIn("git merge-base --is-ancestor \"$FRONTEND_SHA\" FETCH_HEAD", text)

    def test_all_candidate_jobs_run_for_tag_and_manual_dispatch(self):
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertEqual(text.count("if: github.event_name == 'push' || github.event_name == 'workflow_dispatch'"), 6)

    def test_release_tag_and_version_contract_remains_mandatory(self):
        text = WORKFLOW.read_text(encoding="utf-8")
        self.assertIn('bash scripts/release/release_version.sh "$GITHUB_REF_NAME"', text)
        self.assertIn('git fetch --no-tags https://github.com/imboy-pub/imboy-admin-frontend.git main', text)

if __name__ == "__main__":
    unittest.main(verbosity=2)
