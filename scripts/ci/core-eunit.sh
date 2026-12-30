#!/usr/bin/env bash
# Shared non-PostgreSQL regression selection for Ubuntu and Debian CI.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."

core_dir=$(mktemp -d "${TMPDIR:-/tmp}/imboy-core-eunit.XXXXXXXX")
trap 'rm -rf -- "$core_dir"' EXIT
log_file="$core_dir/eunit.log"
# Keep the lease clock test export available even when ebin contains a release BEAM.
erlc -DTEST -o "$core_dir" src/msg_journal_auth_lease.erl
erl -noshell -pa ebin test deps/*/ebin -pa "$core_dir" \
  -eval 'Tests = [
    {generator, fun eb_direct_purge_mixed_pg_tests:environment_restore_test_/0},
    {generator, fun enterprise_asset_driver_pg_tests:environment_isolation_test_/0},
    elib_s3_sign_tests,
    imboy_env_policy_tests,
    {generator, fun imboy_cluster_tests:cluster_config_env_precedence_test_/0},
    {generator, fun imboy_cluster_tests:distribution_fragmented_payload_rpc_roundtrip_test_/0},
    imboy_capacity_config_tests,
    imboy_app_registry_validate_tests,
    e2ee_presign_mime_binding_tests,
    qr_login_pg_failure_tests,
    %% BE-CORE-RELIABILITY #188 (BE-04): a database failure must abort before
    %% business cache invalidation. Hermetic (mocked writes). The denylist
    %% cases went stale silently when the deny-fence transaction landed
    %% because this module only ran in the nightly full track.
    cache_authority_error_tests,
    %% #295 (BE-04): a relationship mutation that the revision-fence
    %% authority refuses must be reported, never answered as success.
    %% Hermetic (mocked friend_ds, cache and response boundaries).
    friend_delete_refused_tests,
    attachment_v3_download_contract_tests,
    group_event_subscription_tests,
    msg_journal_auth_lease_tests,
    msg_journal_ws_session_tests,
    msg_journal_c2c_delivery_tests,
    %% V5.3 witness projection: hermetic receipt, remote transport and witness
    %% lifecycle suites plus the fixed vector tying the v66 imboy-terminal-v1
    %% statement to the SQL fn_witness_quorum message. No PostgreSQL required.
    msg_journal_member_receipt_tests,
    msg_journal_projection_remote_tests,
    msg_journal_projection_witness_tests,
    msg_journal_witness_vector_tests,
    %% T22 organization direct conversations: hermetic event/lease/admission/
    %% envelope/delivery/Olm-claim suites (no PostgreSQL required).
    organization_direct_conversation_event_tests,
    organization_direct_conversation_message_tests,
    organization_direct_conversation_lease_tests,
    organization_direct_conversation_envelope_tests,
    organization_direct_conversation_delivery_tests,
    organization_direct_conversation_olm_claim_tests,
    organization_direct_forward_guard_tests,
    attach_logic_org_dm_tests,
    %% BE-CORE-RELIABILITY #188 (BE-01): supervision/lifecycle matrix on
    %% real supervisor modules with injectable synthetic children, plus the
    %% pre-existing static msg_store_sup_tests and dynamic
    %% imboy_plugin_sup_tests suites. No PostgreSQL required.
    msg_store_sup_tests,
    imboy_plugin_sup_tests,
    be01_supervision_lifecycle_tests,
    be01_supervision_shutdown_tests,
    %% BE-CORE-RELIABILITY #188 (BE-06): table-driven authorization
    %% fail-closed negative matrix (HTTP middleware / WS handshake / WS
    %% journal actions / membership gates × token & identity states), with
    %% zero-side-effect assertions. No PostgreSQL required.
    be06_authorization_negative_matrix_tests
  ], case eunit:test(Tests, [verbose]) of ok -> halt(0); _ -> halt(1) end.' \
  2>&1 | tee "$log_file"

# eunit:test/2 may return ok for an empty selection; require a positive summary.
grep -Eq '^[[:space:]]*(All [1-9][0-9]* tests passed\.|Test passed\.)$' "$log_file" || {
  echo 'ERROR: core EUnit produced no successful nonempty test summary' >&2
  exit 1
}

# IMBOY_QUALITY_PHASE0_EUNIT: exercise the actual admission/lock helpers on
# both hosted OTP29 runners. Older OTP versions cannot execute OTP29 JSON paths.
otp_release=$(erl -noshell -eval 'io:format("~s", [erlang:system_info(otp_release)]), halt(0).' 2>/dev/null)
case "$otp_release" in
  29|30|31)
    (
      quality_beams=$(mktemp -d "${TMPDIR:-/tmp}/imboy-quality-phase0.XXXXXXXX")
      trap 'rm -rf -- "$quality_beams"' EXIT
      erlc -o "$quality_beams" \
        tools/imboy_quality/imboy_quality_guard.erl \
        tools/imboy_quality/imboy_quality_task_owner.erl \
        tools/imboy_quality/imboy_quality_budget.erl \
        tools/imboy_quality/imboy_quality_build.erl \
        tools/imboy_quality/imboy_quality_state.erl \
        tools/imboy_quality/imboy_quality_cli.erl \
        tools/imboy_quality/imboy_quality_full_budget.erl \
        tools/imboy_quality/imboy_quality_resources.erl
      erlc -o "$quality_beams" \
        test/quality/imboy_quality_admission_tests.erl \
        test/quality/imboy_quality_cloud_phase0_tests.erl
      erl -noshell -pa "$quality_beams" ebin test deps/*/ebin \
        -eval 'case eunit:test([imboy_quality_admission_tests, imboy_quality_cloud_phase0_tests], [verbose]) of ok -> halt(0); _ -> halt(1) end.'
    ) 2>&1 | tee "$log_file"
    grep -Eq '^[[:space:]]*(All [1-9][0-9]* tests passed\.|Test passed\.)$' "$log_file" || {
      echo 'ERROR: Phase0 quality EUnit emitted no positive summary' >&2
      exit 1
    }
    ;;
  *) echo "quality Phase0 EUnit deferred for OTP $otp_release (<29)" ;;
esac
