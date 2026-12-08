# Engineering Rule Proposal

Use this template when adding or materially changing a normative engineering rule.

- Rule ID:
- Title:
- Priority: P0 / P1 / P2
- Owner:
- Single authoritative source:
- Scope (repositories, paths, components, events):
- Failure mode / problem:
- Expected value / risk reduction:
- Why existing rules or tools are insufficient:
- False-positive and maintenance cost:
- Enforcement status: ci_blocking / review_required / local_advisory / planned / retired
- Checker / workflow / job / command (or reason automation is not appropriate):
- Positive test:
- Negative test:
- Evidence (commit SHA, workflow run, command, exit code):
- Exception policy / review trigger:
- Rollout and rollback plan (required for new blocking gates):

## Review checklist

- [ ] No duplicate Rule ID or conflicting authority.
- [ ] Existing checker reused where practical.
- [ ] Normative source, registry, checker, tests and workflow updated together.
- [ ] New blocking gate proves both rejection and acceptance.
- [ ] Required resources and execution cost are documented.
- [ ] No existing gate, threshold, coverage policy or baseline is weakened to obtain green CI.
