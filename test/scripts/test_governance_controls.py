"""Regression tests for GOV-V2 mandatory-gate, test-assurance and baseline controls."""
from pathlib import Path
import os
import sys
from unittest.mock import patch
import subprocess
import tempfile
import unittest
import yaml

from scripts.checks.docs import check_governance_controls as guard


class GovernanceControlsTests(unittest.TestCase):
    def fixture(self, root: Path, job_extra: str = "", step_extra: str = "", run: str = "python3 scripts/checks/docs/check_rule_registry.py"):
        (root / "docs/reference/engineering").mkdir(parents=True)
        (root / "docs/reference/engineering/rule-registry.yml").write_text("rules: []\n", encoding="utf-8")
        (root / ".github/workflows").mkdir(parents=True)
        workflow = (
            "name: quality\njobs:\n  required:\n"
            "    runs-on: ubuntu-latest\n"
            + job_extra
            + "    steps:\n"
            + step_extra
            + f"      - name: Run mandatory checker\n        run: {run}\n"
        )
        (root / ".github/workflows/quality.yml").write_text(workflow, encoding="utf-8")
        registry = {
            "rules": [{
                "id": "DEMO-GATE-001",
                "enforcement": {
                    "level": "ci_blocking",
                    "workflow": ".github/workflows/quality.yml",
                    "job": "required",
                    "command": "python3 scripts/checks/docs/check_rule_registry.py",
                },
            }]
        }
        (root / "docs/reference/engineering/rule-registry.yml").write_text(
            yaml.safe_dump(registry), encoding="utf-8"
        )

    def test_required_job_continue_on_error_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root, job_extra="    continue-on-error: true\n")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("job-level continue-on-error" in e for e in errors), errors)

    def test_required_step_false_condition_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root, step_extra="      - name: disabled\n        if: false\n        run: echo skipped\n")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("unconditional false condition" in e for e in errors), errors)

    def test_mandatory_command_success_fallback_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root, run="python3 scripts/checks/docs/check_rule_registry.py || true")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("masked by success fallback" in e for e in errors), errors)


    def test_cross_repository_workflow_is_not_misread_as_local_job(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root)
            registry_path = root / "docs/reference/engineering/rule-registry.yml"
            registry = yaml.safe_load(registry_path.read_text(encoding="utf-8"))
            registry["rules"][0]["enforcement"]["workflow"] = "../imboyadmin/.github/workflows/quality.yml"
            registry_path.write_text(yaml.safe_dump(registry), encoding="utf-8")
            self.assertEqual([], guard.audit_workflow_bypasses(root))

    def test_local_blocking_workflow_requires_explicit_job_mapping(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root)
            registry_path = root / "docs/reference/engineering/rule-registry.yml"
            registry = yaml.safe_load(registry_path.read_text(encoding="utf-8"))
            del registry["rules"][0]["enforcement"]["job"]
            registry_path.write_text(yaml.safe_dump(registry), encoding="utf-8")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("must name a job" in error for error in errors), errors)

    def test_automated_normative_source_change_requires_checker_and_tests(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root)
            registry_path = root / "docs/reference/engineering/rule-registry.yml"
            registry = yaml.safe_load(registry_path.read_text(encoding="utf-8"))
            registry["rules"][0]["source"] = "docs/rule.md"
            registry_path.write_text(yaml.safe_dump(registry), encoding="utf-8")
            event = {"pull_request": {"body": "Rule IDs changed: DEMO-RULE-001"}}
            changes = [("M", "docs/rule.md")]
            errors = guard.validate_change_approvals(root, changes, event)
            self.assertTrue(any("update a governance checker" in e for e in errors), errors)
            self.assertTrue(any("update positive/negative checker tests" in e for e in errors), errors)
            complete = changes + [
                ("M", "scripts/checks/docs/check_rule_registry.py"),
                ("M", "test/scripts/test_rule_registry.py"),
            ]
            self.assertEqual([], guard.validate_change_approvals(root, complete, event))

    def test_registry_change_requires_checker_tests_and_rule_ids(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            event = {"pull_request": {"body": "Rule IDs changed: IMBOY-GOV-NEW-01"}}
            incomplete = [("M", "docs/reference/engineering/rule-registry.yml")]
            errors = guard.validate_change_approvals(root, incomplete, event)
            self.assertTrue(any("update a checker" in e for e in errors), errors)
            self.assertTrue(any("validator tests" in e for e in errors), errors)
            complete = incomplete + [
                ("M", "scripts/checks/docs/check_rule_registry.py"),
                ("M", "test/scripts/test_rule_registry.py"),
            ]
            self.assertEqual(
                ["BLOCKED: rollout ledger/registry change requires exact base and head commits"],
                guard.validate_change_approvals(root, complete, event))

    def make_rollout_git_fixture(self, mutate):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
        ledger_path = root / guard.CANONICAL_LEDGER_PATH
        ledger_path.parent.mkdir(parents=True)
        registry_path = ledger_path.parent / "rule-registry.yml"
        registry = {"rollout_ledger": guard.CANONICAL_LEDGER_PATH, "rules": []}
        ledger = {"rules": [
            {"rule_id": "IMBOY-GOV-NEW-09", "verdict": "PARTIAL", "acceptance": [
                {"item": "existing PASS", "verdict": "PASS", "evidence": "historical note"},
                {"item": "independent review", "verdict": "NOT_RUN"}]},
            {"rule_id": "IMBOY-ADM-V2-08", "verdict": "FAIL", "acceptance": [
                {"item": "existing PASS", "verdict": "PASS", "evidence": "historical note"},
                {"item": "negative case", "verdict": "FAIL"},
                {"item": "pending case", "verdict": "NOT_RUN"}]},
        ]}
        def commit(message):
            subprocess.run(["git", "-C", str(root), "add", "-A"], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "--allow-empty", "-qm", message], check=True)
            return subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        registry_path.write_text(yaml.safe_dump(registry))
        ledger_path.write_text(yaml.safe_dump(ledger))
        base = commit("base")
        mutate(ledger, registry)
        registry_path.write_text(yaml.safe_dump(registry))
        ledger_path.write_text(yaml.safe_dump(ledger))
        head = commit("candidate")
        return root, base, head, registry_path, ledger_path

    def test_rollout_transition_rejects_deleting_non_pass_obligations(self):
        for index in (0, 1):
            def mutate(ledger, registry):
                rule = ledger["rules"][index]
                rule["acceptance"] = [i for i in rule["acceptance"] if i["verdict"] == "PASS"]
                rule["verdict"] = "VERIFIED"
            root, base, head, _, _ = self.make_rollout_git_fixture(mutate)
            errors = guard.validate_change_approvals(
                root, guard.changed_paths(root, base, head),
                {"pull_request": {"labels": [{"name": "test-assurance-approved"}]}},
                base=base, head=head)
            self.assertTrue(any("existing acceptance obligation removed or rewritten" in e for e in errors), errors)

    def test_rollout_transition_rejects_rename_replacement_and_rule_deletion(self):
        def rename(ledger, registry):
            ledger["rules"][0]["acceptance"][1]["item"] = "different easy requirement"
        def remove(ledger, registry):
            ledger["rules"].pop()
        for mutate in (rename, remove):
            root, base, head, _, _ = self.make_rollout_git_fixture(mutate)
            errors = guard.audit_rollout_ledger_transition(root, base, head)
            self.assertTrue(any("existing acceptance obligation removed or rewritten" in e for e in errors), errors)

    def test_rollout_transition_allows_additive_obligations_and_downgrade(self):
        def mutate(ledger, registry):
            rule = ledger["rules"][0]
            rule["acceptance"][0]["verdict"] = "NOT_RUN"
            rule["acceptance"].append({"item": "new negative case", "verdict": "NOT_RUN"})
            rule["verdict"] = "NOT_RUN"
            rule["acceptance"].reverse()
        root, base, head, _, _ = self.make_rollout_git_fixture(mutate)
        self.assertEqual([], guard.audit_rollout_ledger_transition(root, base, head))

    def test_rollout_transition_rejects_pointer_removal_and_workspace_spoof(self):
        def mutate(ledger, registry):
            del registry["rollout_ledger"]
            ledger["rules"][0]["acceptance"].pop()
        root, base, head, registry_path, ledger_path = self.make_rollout_git_fixture(mutate)
        # A clean-looking workspace is not evidence about the committed head.
        for path in (registry_path, ledger_path):
            path.write_bytes(subprocess.check_output(
                ["git", "-C", str(root), "show", f"{base}:{path.relative_to(root)}"]))
        errors = guard.audit_rollout_ledger_transition(root, base, head)
        self.assertTrue(any("retain canonical rollout_ledger reference" in e for e in errors), errors)

    def test_rollout_transition_allows_registry_edit_with_exact_commits(self):
        def mutate(ledger, registry):
            registry["schema_version"] = 2
        root, base, head, _, _ = self.make_rollout_git_fixture(mutate)
        changes = guard.changed_paths(root, base, head) + [
            ("M", "scripts/checks/docs/check_governance_controls.py"),
            ("M", "test/scripts/test_governance_controls.py"),
        ]
        errors = guard.validate_change_approvals(
            root, changes, {"pull_request": {"body": "Rule IDs changed: IMBOY-GOV-NEW-09"}},
            base=base, head=head)
        self.assertEqual([], errors)

    def test_rollout_transition_blocks_deleted_ledger(self):
        root, base, _, _, ledger_path = self.make_rollout_git_fixture(lambda ledger, registry: None)
        ledger_path.unlink()
        subprocess.run(["git", "-C", str(root), "add", "-u"], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "delete ledger"], check=True)
        head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        errors = guard.audit_rollout_ledger_transition(root, base, head)
        self.assertTrue(any("transition audit incomplete" in e for e in errors), errors)

    def test_rollout_transition_rejects_missing_commit(self):
        root, base, head, _, _ = self.make_rollout_git_fixture(lambda ledger, registry: None)
        errors = guard.audit_rollout_ledger_transition(root, base, "f" * 40)
        self.assertTrue(any("transition audit incomplete" in e for e in errors), errors)

    def test_rollout_evidence_transition_rejects_positive_claim_laundering(self):
        def promote(ledger, registry):
            item = ledger["rules"][0]["acceptance"][1]
            item.update(verdict="PASS", evidence="FABRICATED 9999 tests PASS")
            ledger["rules"][0]["verdict"] = "VERIFIED"
        def fabricate(ledger, registry):
            ledger["rules"][0]["acceptance"][0]["evidence"] = "deleted_test.py::test_fake passed"
        def retarget(ledger, registry):
            ledger["rules"][0]["candidate"] = {"imboy": "f" * 40}
        def elevate(ledger, registry):
            ledger["rules"][0]["evidence_tier"] = "unified_window"
        for mutate in (promote, fabricate, retarget, elevate):
            with self.subTest(mutate=mutate.__name__):
                root, base, head, _, _ = self.make_rollout_git_fixture(mutate)
                errors = guard.audit_rollout_ledger_transition(root, base, head)
                self.assertTrue(any("scope-specific exact-SHA receipt" in e for e in errors), errors)

    def test_rollout_evidence_transition_rejects_removing_historical_limitation(self):
        from scripts.checks.docs.check_rule_rollout_ledger import validate_evidence_transition
        before = {"rules": [{"rule_id": "demo", "candidate": {"imboy": "a" * 40},
                             "evidence_tier": "unit", "non_claims": ["not real device"],
                             "acceptance": [{"item": "host only", "verdict": "PASS", "evidence": "as recorded"}]}]}
        after = yaml.safe_load(yaml.safe_dump(before))
        after["rules"][0]["non_claims"] = []
        self.assertTrue(any("limitations cannot be removed" in e for e in
                            validate_evidence_transition(before, after)))

    def rollout_source_fixture(self):
        merge = "a" * 40
        candidate = "b" * 40
        pending = "c" * 40
        repo = "imboy-pub/imboy"
        old = {"rules": [{"rule_id": "demo", "candidate": {"imboy": candidate},
                          "acceptance": [{"item": "not yet verified", "verdict": "NOT_RUN"}],
                          "pull_requests": []}]}
        new = yaml.safe_load(yaml.safe_dump(old))
        new["rules"][0]["pull_requests"] = [{
            "repo": repo, "number": 123, "state": "MERGED", "merge_commit": merge,
        }]
        data = {
            f"{repo}/commits/{candidate}": {"sha": candidate},
            f"{repo}/branches/main": {"name": "main", "commit": {"sha": "e" * 40}},
            f"{repo}/compare/{candidate}...{'e' * 40}?per_page=1": {
                "status": "ahead", "merge_base_commit": {"sha": candidate}},
            f"{repo}/compare/{merge}...{candidate}?per_page=1": {
                "status": "ahead", "merge_base_commit": {"sha": merge}},
            f"{repo}/pulls/123": {"number": 123, "state": "closed", "merged": True,
                                  "merge_commit_sha": merge, "base": {"ref": "main", "repo": {"full_name": repo}},
                                  "head": {"sha": pending, "repo": {"full_name": repo}}},
        }
        return old, new, data, repo, merge, candidate, pending

    def test_rollout_source_transition_accepts_confirmed_main_ancestry(self):
        old, new, data, *_ = self.rollout_source_fixture()
        self.assertEqual([], guard.audit_rollout_source_transition(old, new, data.__getitem__))

    def test_rollout_source_transition_rejects_open_pr_labeled_merged(self):
        old, new, data, repo, *_ = self.rollout_source_fixture()
        data[f"{repo}/pulls/123"].update(state="open", merged=False)
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("MERGED state/commit is not confirmed" in e for e in errors), errors)

    def test_rollout_source_transition_rejects_merge_not_in_candidate(self):
        old, new, data, repo, merge, candidate, _ = self.rollout_source_fixture()
        data[f"{repo}/compare/{merge}...{candidate}?per_page=1"]["status"] = "behind"
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("merge commit not in candidate main history" in e for e in errors), errors)

    def test_rollout_source_transition_rejects_candidate_not_on_main(self):
        old, new, data, repo, _, candidate, _ = self.rollout_source_fixture()
        data[f"{repo}/compare/{candidate}...{'e' * 40}?per_page=1"]["status"] = "diverged"
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("merge commit not in candidate main history" in e for e in errors), errors)

    def test_rollout_source_transition_allows_explicit_pending_pr_without_pass(self):
        old, new, data, repo, _, _, pending = self.rollout_source_fixture()
        new["rules"][0]["candidate"] = {"imboy": pending}
        new["rules"][0]["pull_requests"] = [{"repo": repo, "number": 123, "state": "OPEN", "head_commit": pending}]
        data[f"{repo}/pulls/123"].update(state="open", merged=False)
        data[f"{repo}/commits/{pending}"] = {"sha": pending}
        data[f"{repo}/compare/{pending}...{'e' * 40}?per_page=1"] = {
            "status": "diverged", "merge_base_commit": {"sha": "a" * 40}}
        self.assertEqual([], guard.audit_rollout_source_transition(old, new, data.__getitem__))
        new["rules"][0]["acceptance"][0]["verdict"] = "PASS"
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("candidate is not reachable from main" in e for e in errors), errors)

    def test_rollout_source_transition_blocks_wrong_sha_and_network_failure(self):
        old, new, data, repo, _, candidate, _ = self.rollout_source_fixture()
        data[f"{repo}/commits/{candidate}"] = {"sha": "d" * 40}
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("candidate commit identity mismatch" in e for e in errors), errors)
        def unavailable(path):
            raise OSError("API unavailable")
        errors = guard.audit_rollout_source_transition(old, new, unavailable)
        self.assertTrue(any("BLOCKED: rollout source audit" in e for e in errors), errors)

    def test_rollout_source_transition_rejects_zero_sha_and_removed_pr(self):
        old, new, data, *_ = self.rollout_source_fixture()
        new["rules"][0]["candidate"] = {"imboy": "0" * 40}
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("invalid exact source commit" in e for e in errors), errors)
        errors = guard.audit_rollout_source_transition(new, old, data.__getitem__)
        self.assertTrue(any("PR references cannot be removed" in e for e in errors), errors)

    def test_rollout_source_transition_rejects_wrong_pr_target(self):
        old, new, data, repo, *_ = self.rollout_source_fixture()
        data[f"{repo}/pulls/123"]["base"]["ref"] = "dev"
        errors = guard.audit_rollout_source_transition(old, new, data.__getitem__)
        self.assertTrue(any("wrong PR identity or target" in e for e in errors), errors)

    def test_rollout_source_transition_unchanged_history_never_fetches(self):
        old, new, data, *_ = self.rollout_source_fixture()
        def unexpected(path):
            self.fail(f"untouched history unexpectedly fetched {path}")
        self.assertEqual([], guard.audit_rollout_source_transition(new, new, unexpected))

    def test_deleted_test_requires_maintainer_approval_and_rationale(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            changes = [("D", "test/example_test.erl")]
            self.assertTrue(guard.validate_change_approvals(root, changes, {"pull_request": {}}))
            event = {"pull_request": {
                "labels": [{"name": "test-assurance-approved"}],
                "body": "Test assurance rationale: replaced by an equivalent property test.",
            }}
            self.assertEqual([], guard.validate_change_approvals(root, changes, event, base='a' * 40, head='b' * 40))


    def make_test_git_fixture(self, before: str, after: str):
        tmp = tempfile.TemporaryDirectory()
        root = Path(tmp.name)
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
        test_file = root / "test" / "example_test.py"
        test_file.parent.mkdir(parents=True)
        test_file.write_text(before, encoding="utf-8")
        subprocess.run(["git", "-C", str(root), "add", "."], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "base"], check=True)
        base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        test_file.write_text(after, encoding="utf-8")
        subprocess.run(["git", "-C", str(root), "add", "."], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "remove assertion"], check=True)
        head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        return tmp, root, base, head

    def test_removing_test_assertion_requires_assurance_review(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            subprocess.run(["git", "init", "-q", str(root)], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
            test_file = root / "test/example_test.py"
            test_file.parent.mkdir(parents=True)
            test_file.write_text("def test_delivery():\n    assert deliver() == 'accepted'\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "base"], check=True)
            base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            test_file.write_text("def test_delivery():\n    pass\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "remove assertion"], check=True)
            head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            self.assertTrue(guard.removed_test_assertions(root, base, head, [("M", "test/example_test.py")]))

    def test_unittest_and_mock_assertion_api_removals_are_detected(self):
        variants = [
            "    self.assertEqual(expected, actual)\n",
            "    self.assertRaises(ValueError, run)\n",
            "    mock.assert_called_once_with(payload)\n",
            "    mock.assert_not_called()\n",
            "    assertRaisesRegex(ValueError, 'bad', run)\n",
            "    Assertions.assertEquals(expected, actual)\n",
            "    expect(actual).toBe(expected)\n",
            "    ?assertMatch({ok, _}, result)\n",
            "    t.Errorf('unexpected result: %v', got)\n",
            "    EXPECT_EQ(expected, actual);\n",
        ]
        for assertion in variants:
            with self.subTest(assertion=assertion):
                tmp, root, base, head = self.make_test_git_fixture(
                    "def test_delivery():\n" + assertion,
                    "def test_delivery():\n    pass\n",
                )
                try:
                    self.assertTrue(
                        guard.removed_test_assertions(
                            root, base, head, [("M", "test/example_test.py")]
                        ),
                        assertion,
                    )
                finally:
                    tmp.cleanup()

    def test_atomgit_merge_request_payload_normalizes_approval_context_and_shas(self):
        payload = {
            "event_type": "merge_request",
            "git_commit_no": "b" * 40,
            "git_target_branch_commit_no": "a" * 40,
            "labels": [{"name": "test-assurance-approved"}],
            "object_attributes": {
                "iid": 42,
                "description": "Test assurance rationale: reviewed replacement.",
            },
        }
        self.assertEqual(("a" * 40, "b" * 40), guard.event_revisions(payload))
        event = guard.normalize_pr_event(payload)
        self.assertEqual(
            [{"name": "test-assurance-approved"}],
            event["pull_request"]["labels"],
        )
        self.assertIn("Test assurance rationale:", event["pull_request"]["body"])

    def test_atomgit_context_pull_request_payload_is_supported(self):
        payload = {"pull_request": {
            "labels": [{"name": "ratchet-baseline-approved"}],
            "body": "Baseline change record: BACKEND-BASELINE-001",
            "base": {"sha": "a" * 40},
            "head": {"sha": "b" * 40},
        }}
        self.assertEqual(("a" * 40, "b" * 40), guard.event_revisions(payload))
        self.assertIn(
            "ratchet-baseline-approved",
            {x["name"] for x in guard.normalize_pr_event(payload)["pull_request"]["labels"]},
        )

    def test_gitcode_workflow_requires_exact_1200_2000_file_size_ratchet(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            workflow = root / ".gitcode/workflows/quality.yml"
            workflow.parent.mkdir(parents=True)
            workflow.write_text(
                "jobs:\n"
                "  migrations:\n    steps:\n      - run: bash migrations.sh\n"
                "  architecture-gates:\n    steps:\n      - run: bash architecture.sh\n"
                "  governance-controls:\n    steps:\n"
                "      - run: python3 test_governance_controls.py\n"
                "      - run: python3 check_governance_controls.py\n"
                "      - run: echo $ATOMGIT_EVENT_PATH\n",
                encoding="utf-8",
            )
            errors = guard.audit_gitcode_workflow(root)
            self.assertTrue(any("file_size_ratchet.py" in item for item in errors), errors)

    def test_gitcode_workflow_requires_governance_job(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            workflow = root / ".gitcode/workflows/quality.yml"
            workflow.parent.mkdir(parents=True)
            workflow.write_text(
                "jobs:\n"
                "  migrations:\n    steps:\n      - run: bash check.sh\n"
                "  architecture-gates:\n    steps:\n      - run: bash arch.sh\n",
                encoding="utf-8",
            )
            errors = guard.audit_gitcode_workflow(root)
            self.assertTrue(any("governance-controls" in item for item in errors), errors)

    def test_gitcode_workflow_allows_grep_no_match_fallback_outside_governance_gate(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            workflow = root / ".gitcode/workflows/quality.yml"
            workflow.parent.mkdir(parents=True)
            source = Path(__file__).resolve().parents[2] / ".gitcode/workflows/quality.yml"
            spec = yaml.safe_load(source.read_text())
            steps = spec["jobs"]["architecture-gates"]["steps"]
            steps.append({"run": "grep pattern file || true"})
            workflow.write_text(yaml.safe_dump(spec), encoding="utf-8")
            self.assertEqual([], guard.audit_gitcode_workflow(root))

    def test_atomgit_workflow_steps_classify_native_events_without_pr_payload(self):
        root = Path(__file__).resolve().parents[2]
        workflow = yaml.safe_load((root / ".gitcode/workflows/quality.yml").read_text())
        env = {key: value for key, value in os.environ.items() if not key.startswith("GITHUB_")}
        for job in ("governance-controls", "architecture-gates"):
            [step] = [step for step in workflow["jobs"][job]["steps"]
                      if "ATOMGIT_EVENT_PATH" in step.get("env", {})]
            for event, expected in (("Push", 0), ("Manual", 0), ("MR", 2), ("unknown", None)):
                with self.subTest(job=job, event=event):
                    run = subprocess.run(
                        ["bash", "-c", step["run"]], cwd=root, text=True, capture_output=True,
                        env={**env, "ATOMGIT_EVENT_NAME": event, "ATOMGIT_EVENT_PATH": ""},
                    )
                    if expected is None:
                        self.assertNotEqual(0, run.returncode)
                    else:
                        self.assertEqual(expected, run.returncode, run.stdout + run.stderr)
                    if run.returncode:
                        self.assertIn("BLOCKED", run.stdout + run.stderr)

    def test_github_quality_gate_rechecks_approval_labels_and_pr_description(self):
        workflow = Path(__file__).resolve().parents[2] / ".github/workflows/quality.yml"
        spec = yaml.safe_load(workflow.read_text())
        triggers = spec.get("on", spec.get(True))
        pr = triggers["pull_request"]
        expected = {"opened", "synchronize", "reopened", "labeled", "unlabeled", "edited"}
        self.assertTrue(expected.issubset(pr.get("types", [])), pr)
        governance = spec["jobs"]["governance-controls"]
        self.assertNotIn("if", governance)
        [audit] = [step for step in governance["steps"] if "check_governance_controls.py" in step.get("run", "")]
        self.assertNotIn("if", audit)

    def test_gitcode_workflow_requires_documented_events_and_checker_step_context(self):
        path = Path(".gitcode/workflows/quality.yml")
        source = Path(__file__).resolve().parents[2] / path
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / path).parent.mkdir(parents=True)
            spec = yaml.safe_load(source.read_text())
            spec[True]["pull_request"]["types"] = ["opened", "reopened", "updated", "labeled", "unlabeled"]
            for step in spec["jobs"]["architecture-gates"]["steps"]:
                if "file_size_ratchet.py --base-ref" in step.get("run", ""):
                    del step["env"]["ATOMGIT_EVENT_PATH"]
            (root / path).write_text(yaml.safe_dump(spec), encoding="utf-8")
            errors = guard.audit_gitcode_workflow(root)
            for activity in ("open", "reopen", "update"):
                self.assertIn(f"GitCode pull_request missing activity {activity}", errors)
            self.assertTrue(any("checker step must map atomgit.event_path" in err for err in errors))

    def test_gitcode_governance_job_rejects_success_fallback(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            workflow = root / ".gitcode/workflows/quality.yml"
            workflow.parent.mkdir(parents=True)
            workflow.write_text(
                "jobs:\n"
                "  migrations:\n    steps:\n      - run: bash migration.sh\n"
                "  architecture-gates:\n    steps:\n      - run: bash arch.sh\n"
                "  governance-controls:\n    steps:\n"
                "      - run: python3 -m unittest discover -s test/scripts -p test_governance_controls.py\n"
                "      - run: python3 scripts/checks/docs/check_governance_controls.py || true\n"
                "      - run: test -n \"$ATOMGIT_EVENT_PATH\"\n",
                encoding="utf-8",
            )
            errors = guard.audit_gitcode_workflow(root)
            self.assertTrue(any("may mask failure" in item for item in errors), errors)

    def test_feature_manifest_overseas_baseline_requires_approval(self):
        path = "config/product-feature-manifests/overseas_baseline.json"
        self.assertTrue(guard.is_baseline(path))
        errors = guard.validate_change_approvals(
            Path("."),
            [("M", path)],
            {"pull_request": {}},
        )
        self.assertTrue(any("ratchet-baseline-approved" in error for error in errors), errors)

    def test_coverage_config_change_requires_review_label(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            changes = [("M", "sonar-project.properties")]
            errors = guard.validate_change_approvals(root, changes, {"pull_request": {}})
            self.assertTrue(any("test-assurance-approved" in e for e in errors), errors)

    def make_baseline_git_fixture(self, root: Path):
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
        baseline = root / ".qa/elvis-baseline.tsv"
        baseline.parent.mkdir(parents=True, exist_ok=True)
        baseline.write_text("old fingerprint\\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(root), "add", ".qa/elvis-baseline.tsv"], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "baseline before"], check=True)
        base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        before_blob = subprocess.check_output(
            ["git", "-C", str(root), "rev-parse", f"{base}:.qa/elvis-baseline.tsv"], text=True
        ).strip()
        baseline.write_text("new fingerprint\\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(root), "add", ".qa/elvis-baseline.tsv"], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "baseline after"], check=True)
        head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        after_blob = subprocess.check_output(
            ["git", "-C", str(root), "rev-parse", f"{head}:.qa/elvis-baseline.tsv"], text=True
        ).strip()
        ledger = root / "docs/reference/engineering/baseline-change-records.yml"
        ledger.parent.mkdir(parents=True, exist_ok=True)
        ledger.write_text(yaml.safe_dump({
            "schema_version": 2,
            "records": [{
                "id": "BASELINE-2026-001",
                "files": [".qa/elvis-baseline.tsv"],
                "reason": "remove verified stale fingerprints",
                "linked_issue": "#123",
                "owner": "backend",
                "reviewer": "core",
                "before_commit_sha": base,
                "before_blob_shas": {".qa/elvis-baseline.tsv": before_blob},
                "after_blob_shas": {".qa/elvis-baseline.tsv": after_blob},
                "generated_by": "pinned elvis baseline command",
                "summary": "replaced one verified stale fingerprint",
            }],
        }), encoding="utf-8")
        return base, head, before_blob, after_blob

    def test_baseline_change_requires_label_record_and_real_blob_evidence(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            base, head, _, _ = self.make_baseline_git_fixture(root)
            changes = [("M", ".qa/elvis-baseline.tsv")]
            body = "Baseline change record: BASELINE-2026-001"
            event = {"pull_request": {
                "labels": [{"name": "ratchet-baseline-approved"}],
                "body": body,
            }}
            self.assertEqual(
                [],
                guard.validate_change_approvals(root, changes, event, base=base, head=head),
            )

    def test_baseline_record_rejects_impossible_head_commit_self_reference(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            base, head, _, _ = self.make_baseline_git_fixture(root)
            ledger = root / "docs/reference/engineering/baseline-change-records.yml"
            data = yaml.safe_load(ledger.read_text(encoding="utf-8"))
            data["records"][0]["after_blob_shas"][".qa/elvis-baseline.tsv"] = head
            ledger.write_text(yaml.safe_dump(data), encoding="utf-8")
            errors = guard.validate_baseline_record(
                root, {".qa/elvis-baseline.tsv"},
                "Baseline change record: BASELINE-2026-001", base, head,
            )
            self.assertTrue(any("does not match" in error for error in errors), errors)

    def test_baseline_record_must_cover_exact_changed_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            base, head, _, _ = self.make_baseline_git_fixture(root)
            errors = guard.validate_baseline_record(
                root,
                {".qa/elvis-baseline.tsv", "dialyzer.baseline"},
                "Baseline change record: BASELINE-2026-001",
                base,
                head,
            )
            self.assertTrue(any("does not cover changed file" in e for e in errors), errors)

    def test_missing_pull_request_event_payload_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root)
            subprocess.run(["git", "init", "-q", str(root)], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "base"], check=True)
            base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            (root / "changed.txt").write_text("change\\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "head"], check=True)
            head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            env = {
                "GITHUB_EVENT_NAME": "pull_request",
                "BASE_SHA": base,
                "HEAD_SHA": head,
                "GITHUB_EVENT_PATH": "",
            }
            with patch.dict(os.environ, env, clear=False), patch.object(sys, "argv", ["checker", "--repo-root", str(root)]):
                self.assertEqual(1, guard.main())

    def test_js_and_jsx_spec_files_are_classified_as_tests(self):
        for path in (
            "src/features/user/user.test.js",
            "src/features/user/user.test.jsx",
            "src/features/user/user.spec.js",
            "src/features/user/user.spec.jsx",
        ):
            self.assertTrue(guard.is_test(path), path)

    def test_removed_skip_marker_is_detected_as_test_assurance_change(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            subprocess.run(["git", "init", "-q", str(root)], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
            test_file = root / "test/example_test.py"
            test_file.parent.mkdir(parents=True)
            test_file.write_text("import pytest\\n@pytest.mark.skip(reason='temporary')\\ndef test_case():\\n    assert True\\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "base"], check=True)
            base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            test_file.write_text("def test_case():\\n    assert True\\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "remove skip"], check=True)
            head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            self.assertTrue(guard.removed_test_assertions(root, base, head, [("M", "test/example_test.py")]))

    def test_baseline_record_requires_real_before_and_after_blob_shas(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            base, head, _, _ = self.make_baseline_git_fixture(root)
            ledger = root / "docs/reference/engineering/baseline-change-records.yml"
            data = yaml.safe_load(ledger.read_text(encoding="utf-8"))
            data["records"][0]["before_blob_shas"][".qa/elvis-baseline.tsv"] = "a" * 40
            ledger.write_text(yaml.safe_dump(data), encoding="utf-8")
            errors = guard.validate_baseline_record(
                root, {".qa/elvis-baseline.tsv"},
                "Baseline change record: BASELINE-2026-001", base, head,
            )
            self.assertTrue(any("does not match" in e for e in errors), errors)



class SqliteRolloutReceiptTests(unittest.TestCase):
    """Small synthetic archives for negative probes; no network or Flutter rerun."""

    def fixture(self, *, skipped=False, root_user=False, omit_raw_done=False):
        import base64
        import hashlib
        import io
        import json
        import zipfile
        from scripts.checks.docs.check_rule_rollout_ledger import (
            SQLITE_RECEIPT_EVIDENCE, SQLITE_RECEIPT_SCOPE,
        )

        sha = guard._sha256
        candidate, tree = "a" * 40, "b" * 40
        target = guard.SQLITE_TARGET
        blobs, metadata = {}, {}
        repo_path = guard.SQLITE_REPO
        for path in guard.SQLITE_REVIEWED_BLOBS:
            source = path.encode()
            blob = hashlib.sha1(b"blob " + str(len(source)).encode() + b"\0" + source).hexdigest()
            blobs[path] = blob
            metadata[f"{repo_path}/contents/{path}?ref={candidate}"] = {
                "type": "file", "path": path, "sha": blob, "encoding": "base64",
                "content": base64.b64encode(source).decode(),
            }
        for key, value in [
            ("SQLITE_REVIEWED_BLOBS", blobs), ("SQLITE_CASES", 1),
            ("SQLITE_CASE_NAMES_SHA256", sha(b'["reviewed case"]')),
        ]:
            patcher = patch.object(guard, key, value)
            patcher.start()
            self.addCleanup(patcher.stop)
        root = "/worker/execution-linux-sqlite-ffi"
        prefix = "batches/0000/attempt-1/"
        members = {}

        def dump(obj):
            return json.dumps(obj).encode()

        def put(name, raw):
            path = prefix + name
            members[path] = raw
            return root + "/" + path, sha(raw)

        def events(values):
            return b"\n".join(dump(event) for event in values)

        test_events = [
            {"type": "suite", "suite": {"id": 10, "platform": "vm", "path": "/checkout/" + target}},
            {"type": "testStart", "test": {"suiteID": 10, "id": 1, "name": "reviewed case", "metadata": {"skip": skipped}}},
            {"type": "testDone", "testID": 1, "result": "success", "hidden": False, "skipped": skipped},
        ]
        machine_events = test_events[:-1] if omit_raw_done else test_events
        log, log_sha = put("machine.jsonl", events(machine_events + [{"type": "done", "success": True}]))
        evidence, evidence_sha = put("evidence.jsonl", events(test_events))
        context = {"schema_version": 1, "host_platform": "linux", "euid": 0 if root_user else 1001,
                   "linux_cap_eff": "0000000000000000"}
        cp, cs = put("execution-context.json", dump(context))
        context_ref = {"path": cp, "sha256": cs, "value": context}
        command = ["flutter", "test", "--machine", target]
        process, process_sha = put("process.json", dump({
            "exit_code": 0, "error": None, "command": command, "machine": log,
            "machine_sha256": log_sha, "log_sha256": log_sha, "execution_context": context_ref,
        }))
        counts = {"passed": 1, "failed": 0, "skipped": 0, "executed": 1, "actually_run": 1}
        instance = {"target": target, "commit": candidate, "platform": "linux", "suite": "sqlite-ffi",
                    "required": True, "selected": True}
        row = dict(instance, profile="pr", product_profile="phase1_delivery", role="primary",
                   variant="default", status="PASS", counts=counts, attempts=[{
                       "fingerprint": {"app_head": candidate, "backend_head": "NOT_USED", "target_sha256": sha(target.encode())},
                       "process_exit_code": 0, "instance": instance, "command": command,
                       "evidence": evidence, "evidence_sha256": evidence_sha, "log": log, "log_sha256": log_sha,
                       "process_receipt": process, "process_receipt_sha256": process_sha,
                       "execution_context": context_ref, "execution_errors": [],
                       "parsed": dict(counts, test_status="PASS"),
                   }])
        members.update({
            "source-checkout.json": dump({"schema_version": 1, "scope": "source-checkout-only", "status": "BOUND",
                                           "repositories": {"app": {"head": candidate, "tree": tree, "changed_paths": [],
                                                                    "diff_sha256": sha(b"")}}}),
            "results.json": dump({"artifact_root": root, "results": [row]}),
            "summary.json": dump({"status": "PASS", "exit_code": 0, "scope": "worker", "commit": candidate,
                                  "missing_instances": [], "upstream_failed": [], "results": [row]}),
        })
        output = io.BytesIO()
        with zipfile.ZipFile(output, "w") as archive:
            for name, raw in members.items():
                archive.writestr(name, raw)
        raw = output.getvalue()
        digest = "sha256:" + sha(raw)
        run_key = f"{repo_path}/actions/runs/11"
        jobs_key = run_key + "/attempts/1/jobs?per_page=100"
        artifacts_key = run_key + "/artifacts?per_page=100"
        meta_repo = {"full_name": repo_path, "id": 1}
        job = {"id": 22, "name": "PR tests (linux, sqlite-ffi)", "run_id": 11, "run_attempt": 1,
               "head_sha": candidate, "status": "completed", "conclusion": "success",
               "started_at": "2026-12-14T00:00:00Z", "completed_at": "2026-12-14T00:10:00Z",
               "steps": [{"name": name, "status": "completed", "conclusion": "success"} for name in (
                   "Verify actual source checkouts", "Run declared PR instances and collect coverage in the same run",
                   "Upload execution evidence even after failure")]}
        art = {"id": 33, "name": guard.SQLITE_ARTIFACT_NAME, "digest": digest, "expired": False,
               "created_at": "2026-12-14T00:09:00Z", "updated_at": "2026-12-14T00:09:00Z",
               "size_in_bytes": len(raw), "workflow_run": {"id": 11, "head_sha": candidate, "head_branch": "main",
                                                            "repository_id": 1, "head_repository_id": 1}}
        metadata.update({
            run_key: {"id": 11, "run_attempt": 1, "head_sha": candidate, "path": ".github/workflows/ci.yml",
                      "event": "push", "head_branch": "main", "status": "completed", "conclusion": "success",
                      "repository": meta_repo, "head_repository": meta_repo},
            jobs_key: {"total_count": 1, "jobs": [job]},
            artifacts_key: {"total_count": 1, "artifacts": [art]},
            f"{repo_path}/commits/{candidate}": {"sha": candidate, "commit": {"tree": {"sha": tree}}},
        })
        item_text, evidence_text = next(iter(SQLITE_RECEIPT_EVIDENCE.items()))
        item = {"item": item_text, "verdict": "PASS", "evidence": evidence_text, "receipt": {
            "scope": SQLITE_RECEIPT_SCOPE, "run_id": 11, "attempt": 1, "job_id": 22, "artifact_id": 33,
            "artifact_digest": digest,
        }}
        rule = {"rule_id": "IMBOY-APP-V2-03", "candidate": {"imboyapp": candidate},
                "evidence_tier": "unit", "acceptance": [item]}
        return rule, item, metadata, raw, run_key, job, art

    def verify(self, fixture):
        rule, item, metadata, raw, *_ = fixture
        guard.verify_sqlite_rollout_receipt(rule, item, metadata.__getitem__, lambda _: raw)

    def test_exact_receipt_allows_only_bound_pass_transition(self):
        from scripts.checks.docs.check_rule_rollout_ledger import validate_evidence_transition
        f = self.fixture()
        self.verify(f)
        rule = f[0]
        before = {"rules": [dict(rule, acceptance=[{"item": f[1]["item"], "verdict": "NOT_RUN"}])]}
        after = {"rules": [rule]}
        self.assertTrue(validate_evidence_transition(before, after))
        self.assertEqual([], validate_evidence_transition(before, after, lambda *_: self.verify(f)))

    def test_metadata_mutations_fail_closed(self):
        for kind in ("wrong_sha", "old_attempt", "wrong_job", "skipped_step", "expired", "old_artifact",
                     "wrong_digest", "removed_test", "modified_source", "wrong_workflow"):
            with self.subTest(kind=kind):
                f = self.fixture()
                rule, item, metadata, raw, run, job, artifact = f
                source_key = f"{guard.SQLITE_REPO}/contents/{guard.SQLITE_TARGET}?ref={rule['candidate']['imboyapp']}"
                if kind == "wrong_sha": metadata[run]["head_sha"] = "c" * 40
                if kind == "old_attempt": metadata[run]["run_attempt"] = 2
                if kind == "wrong_job": job["id"] = 99
                if kind == "skipped_step": job["steps"][1]["conclusion"] = "skipped"
                if kind == "expired": artifact["expired"] = True
                if kind == "old_artifact":
                    artifact.update(created_at="2026-12-13T00:00:00Z", updated_at="2026-12-13T00:00:00Z")
                if kind == "wrong_digest": artifact["digest"] = "sha256:" + "c" * 64
                if kind == "removed_test": del metadata[source_key]
                if kind == "modified_source": metadata[source_key]["content"] = "ZmFrZQ=="
                if kind == "wrong_workflow": metadata[run]["path"] = ".github/workflows/unrelated.yml"
                with self.assertRaises((ValueError, KeyError)):
                    self.verify(f)

    def test_self_consistent_skipped_or_privileged_or_incomplete_archive_rejected(self):
        for kwargs in ({"skipped": True}, {"root_user": True}, {"omit_raw_done": True}):
            with self.subTest(kwargs=kwargs):
                with self.assertRaises(ValueError):
                    self.verify(self.fixture(**kwargs))

    def test_forged_nonempty_claim_and_wrong_tier_rejected(self):
        for change in ("evidence", "tier", "item", "bytes"):
            with self.subTest(change=change):
                f = self.fixture()
                rule, item, metadata, raw, *_ = f
                if change == "evidence": item["evidence"] = "all tests passed"
                if change == "tier": rule["evidence_tier"] = "real_device"
                if change == "item": item["item"] = "Unreviewed unrelated obligation"
                if change == "bytes": f = (*f[:3], raw[:-1], *f[4:])
                with self.assertRaises(ValueError):
                    self.verify(f)


if __name__ == "__main__":
    unittest.main(verbosity=2)
