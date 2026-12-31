# V5.3 native projection ownership recheck / 原生独占投影补验

This is a dedicated acceptance suite for **OWN-01 through OWN-16**, not a new formal PG30 run. / 这是 OWN-01 至 OWN-16 的定向验收入口，不是重新执行正式 PG30 停库。

The historical C17 run (GitHub Actions 52769144393) has an immutable 1800-second outage receipt, but no original native release archive was uploaded. The new job independently rebuilds the exact frozen blue/green source pair in the recorded x64 Ubuntu/OTP/APT root. It compares the actual rebuilt manifests and archive digest to C17 and records differences rather than inventing identity. / 复现制品摘要必核；不同摘要不放行 C17 同制品裁决。

## Execution / 执行方式

- Only a non-forced push to the dedicated ci/pg30-v53-owner-native-recheck remote ref may trigger the dedicated workflow, and only run attempt 1. Updating that ref requires authorization; no other refs are affected. It never calls the formal outage controller, even if all tests pass.
- The native builder uses Linux x86_64 Ubuntu 24.04 and the same frozen candidate, exact Ubuntu snapshot and verified PostgreSQL 18.7 prefix. run-native.sh is invoked inside a network-disabled ephemeral test-runtime layer derived from the original publisher after the exact artifact comparison. Python and the non-root OS account are provisioned explicitly; the layer must retain every existing package version using these two verified product releases, with separate socket-only owned PG clusters per test. No production or shared state. The only short PG availability fault is the isolated 12-second OWN-14 process-tree suspension, with exact process identity verification and cleanup.
- cases/ holds 17 separately compiled fixture cases (16 obligations, with two independent renewal and mixed-version controls). case-manifest.json binds the tested local fixture source, native path adapter, expected terminal marker and obligation. Actual backend clients explicitly load each release's BEAMs, excluding Ra and proving the Journal application is not started (its signer module is required); Journal nodes load the unchanged blue release's own Journal/Ra. The fixture-only signer fault delegates to the actual strict signer, no production test backdoor.
- audit_cases.py independently checks every case status, log hash, terminal marker and the exact critical loaded BEAM hashes, and requires original artifact equality for its exact C17 artifact pass. The original C17 receipt is never edited. own-native-recheck.json is a separate result. No hand signature substitutes for runtime data.
- Only explicitly allowlisted marker logs, fixed stage/exit/line diagnostics and summaries are uploaded. Test private logs, generated key material, socket files and PG data are never uploaded.
- On local ARM64: offline static checks only for the native entry; the existing local evidence tested the original fixtures. Run python3 -B -m unittest test_audit_cases from this directory, bash -n run-native.sh, shellcheck run-native.sh tls.sh, and actionlint on the dedicated workflow. Native acceptance is NOT_RUN until a real approved native execution.

## Acceptance / 裁决

All 17 cases must be executed, every required actual binding and result must agree, and rebuilt artifacts must match original C17 for NATIVE_OWN_EXACT_C17_ARTIFACT_PASS. A mismatch, setup failure, missing or inconsistent case remains HOLD. The new job does not repeat or claim a new 1800-second window. / 仅实证通过；缺证保持 HOLD，不更改旧回执，不重复30分钟正式停库，不绕过权限与版本门。
