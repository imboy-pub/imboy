#!/usr/bin/env bash
# Source from the disposable PG30 Actions lane. Only fixed codes leave private logs.
pg30_mark() {
    local stage=$1 status=$2 rc=$3 reason=$4 path=${PG30_DIAGNOSTICS_FILE:?}
    case "$stage" in
        native_deps|baseline_release|witness_verifier|wip_release|publisher|publisher_root|base_pull|base_manifest|publisher_receipts|candidate_archive|candidate_archive_admission|fixture_inputs|fixture_image|fixture_image_receipt|fixture_launch_admission|fixture_receipts|fixture_migrations|fixture_reset|backend_host_policy|live_wheels|live_inputs|live_renderer_contract|live_readiness|live_receipt|bluegreen_rehearsal|bluegreen_proof) ;;
        *) return 2 ;;
    esac
    case "$status:$rc:$reason" in
        START:0:not_finished|PASS:0:ok) ;;
        FAIL:*) [[ $rc =~ ^[1-9][0-9]{0,2}$ && $reason =~ ^[a-z0-9_]+$ ]] || return 2 ;;
        *) return 2 ;;
    esac
    if [[ $status == FAIL ]]; then
        case "$reason" in
            dep_transport|dep_revision|dep_overlay|dep_rebar|dep_makefile|erl_compile|relx_failed|release_manifest|build_memory|build_make_failed|witness_verifier_build_failed|witness_verifier_toolchain_missing|wip_raw_duplicate|wip_slot_duplicate|wip_origin_invalid|wip_invocation_duplicate|wip_payload_duplicate) ;;
            base_digest_unavailable|base_registry_rate_limited|base_registry_transport|fixture_docker_start_failed|fixture_extension_create_or_probe|fixture_extension_probe_mismatch|fixture_extension_version_or_inventory|fixture_image_architecture|fixture_image_binary_runtime|fixture_image_binding|fixture_image_payload_integrity|fixture_image_permission|fixture_c2g_runtime_acl|fixture_migration_binding|fixture_migration_sql_admission|fixture_pg_physical_identity|fixture_pg_readiness|fixture_pg_sql_failed|fixture_receipt_missing_or_invalid|fixture_resource_isolation|fixture_strict_migrator_failed|frozen_archive_binding|invalid_fixture_image_id|invariant_refused|publisher_checksum_binding|publisher_elf_not_classified|publisher_garage_binding|publisher_host_package_missing|publisher_installed_version_not_resolvable|publisher_manifest_binding|publisher_migration_binding|publisher_pg_artifact_binding|publisher_shared_library_missing|publisher_shared_library_unowned|publisher_template_binding|publisher_unsafe_artifact|runner_disk_exhausted|ubuntu_archive_transport|ubuntu_snapshot_setup_refused|ubuntu_snapshot_ca_unreadable|ubuntu_snapshot_signing_refused|ubuntu_exact_package_plan_conflict|ubuntu_exact_package_unavailable|ubuntu_solver_refused|ubuntu_exact_lock_policy_refused|live_inputs_unbound|live_host_policy_unavailable|live_python_requirements_failed|live_renderer_contract_failed|live_fixture_binding_failed|live_pg_roles_failed|live_scoped_pg_failed|live_release_ownership_failed|live_garage_failed|live_backend_launch_failed|live_readyz_failed|live_identity_failed|live_c2g_failed|live_tokens_failed|live_fixed_short_failed|live_fixed_formal_failed|live_bluegreen_gate_failed|live_baseline_membership_failed|live_baseline_diagnostic_failed|live_receipt_failed|unclassified_in_stage) ;;
            *) return 2 ;;
        esac
    fi
    [[ -f $path && ! -L $path && -O $path ]] || return 2
    printf '%s\t%s\t%s\t%s\n' "$stage" "$status" "$rc" "$reason" >> "$path"
    printf 'PG30_STAGE %s %s rc=%s code=%s\n' "$stage" "$status" "$rc" "$reason" >&2
}

pg30_classify() {
    local stage=$1 log=$2 code=unclassified_in_stage
    [[ -f $log && ! -L $log ]] || { printf '%s\n' "$code"; return; }
    match() { LC_ALL=C grep -Eiq -- "$1" "$log"; }
    if match 'No space left on device|not enough space'; then
        code=runner_disk_exhausted
    else
        case "$stage" in
            native_deps|baseline_release|wip_release)
                if match '^ValueError: identical raw builds cannot be distinguished by slot labels$'; then code=wip_raw_duplicate
                elif match '^ValueError: duplicate slot manifests$'; then code=wip_slot_duplicate
                elif match '^ValueError: duplicate build invocation$'; then code=wip_invocation_duplicate
                elif match '^ValueError: identical release payloads$'; then code=wip_payload_duplicate
                elif match '^ValueError: (build origin mismatch|invalid build invocation|stale build invocation|expected a regular non-symlink file: build-(blue|green)[.]cid)$'; then code=wip_origin_invalid
                elif match 'oom-kill|out of memory|cannot allocate memory'; then code=build_memory
                elif match 'throttle checkout must match the pinned overlay base'; then code=dep_overlay
                elif match 'not our ref|invalid reference|reference is not a tree|couldn.t find remote ref'; then code=dep_revision
                elif match 'could not resolve host|connection timed out|connection reset|RPC failed|TLS connection|returned error: (403|429|5[0-9][0-9])|fatal: unable to access'; then code=dep_transport
                elif match 'Failed to eval:.*rebar|cannot find rebar|rebar3.*(failed|not found)'; then code=dep_rebar
                elif match 'No Makefile to build dependency|No rule to make target .*erlang[.]mk'; then code=dep_makefile
                elif match '[.]erl:[0-9]+:([0-9]+:)?[[:space:]]*(syntax error|function .* undefined|undefined |cannot |illegal |variable .* unsafe|head mismatch)|[[][^]]+[.]beam[]] Error'; then code=erl_compile
                elif match 'relx.*(failed|error)|Failed to solve release|unable to solve release'; then code=relx_failed
                elif match 'FAILED open or read|checksum mismatch|did NOT match|manifest mismatch'; then code=release_manifest
                elif match 'make rel 失败|make(\[[0-9]+\])?: \*\*\*'; then code=build_make_failed
                fi ;;
            witness_verifier)
                if match 'pg_config|PGXS|command not found|No such file or directory'; then code=witness_verifier_toolchain_missing
                elif match 'error:|undefined reference|make(\[[0-9]+\])?: \*\*\*'; then code=witness_verifier_build_failed
                fi ;;
            publisher)
                if match '发布机缺少必需已安装包'; then code=publisher_host_package_missing
                elif match 'APT无法解析已安装版本依赖'; then code=publisher_installed_version_not_resolvable
                elif match 'ldd发现缺库|发布机动态库不全'; then code=publisher_shared_library_missing
                elif match 'ldd无法检查动态产物'; then code=publisher_elf_not_classified
                elif match '不属于已安装系统包'; then code=publisher_shared_library_unowned
                elif match '不符合当前渲染器合同|sys.config 不是|vm.args 不是'; then code=publisher_template_binding
                elif match 'PG缺少|词典与固定源码不同'; then code=publisher_pg_artifact_binding
                elif match '迁移缺失或字节不同|迁移集合与源码不同'; then code=publisher_migration_binding
                elif match '产物完整性失败|校验表未精确覆盖'; then code=publisher_manifest_binding
                elif match '拒绝封装|不允许设备'; then code=publisher_unsafe_artifact
                elif match 'Garage二进制与固定源码|Garage执行版本'; then code=publisher_garage_binding
                fi ;;
            base_pull)
                if match 'manifest unknown|no matching manifest|not found'; then code=base_digest_unavailable
                elif match 'too many requests|toomanyrequests|rate limit'; then code=base_registry_rate_limited
                elif match 'TLS handshake timeout|x509|connection refused|timed out|lookup .* no such host'; then code=base_registry_transport
                fi ;;
            publisher_receipts|candidate_archive|candidate_archive_admission|fixture_inputs)
                if match 'ELF|BEAM|build receipt|archive SHA|archive member'; then code=frozen_archive_binding
                elif match '校验表|完整性|sha256sum|differ'; then code=publisher_checksum_binding
                fi ;;
            publisher_root|fixture_image)
                if match 'PG30_SNAPSHOT_REFUSED:ca_unreadable|Could not load certificates'; then code=ubuntu_snapshot_ca_unreadable
                elif match 'PG30_SNAPSHOT_REFUSED:(argument_contract|archive_keyring_missing|architecture_mismatch)'; then code=ubuntu_snapshot_setup_refused
                elif match 'NO_PUBKEY|EXPKEYSIG|could not be verified|repository .+ is not signed'; then code=ubuntu_snapshot_signing_refused
                elif match "Version .+ was not found|version .+ not found|no installation candidate|Unable to locate package"; then code=ubuntu_exact_package_unavailable
                elif match 'PG30_APT_REFUSED:lock_policy'; then code=ubuntu_exact_lock_policy_refused
                elif match 'PG30_APT_REFUSED:resolver'; then code=ubuntu_solver_refused
                elif match 'APT计划需要未锁定包|APT计划包含删除软件包|unmet dependencies|held broken packages'; then code=ubuntu_exact_package_plan_conflict
                elif match 'Could not resolve|Failed to fetch|TLS handshake|Certificate verification'; then code=ubuntu_archive_transport
                elif match 'permission denied|operation not permitted'; then code=fixture_image_permission
                elif match 'sha256sum|checksum'; then code=fixture_image_payload_integrity
                elif match 'exec format error|no matching manifest'; then code=fixture_image_architecture
                elif match 'not found|error while loading shared libraries'; then code=fixture_image_binary_runtime
                fi ;;
            fixture_launch_admission)
                if match 'loopback PG readiness|startup/loopback|fixture not ready'; then code=fixture_pg_readiness
                elif match 'system identifier|SQL DB/version/identity'; then code=fixture_pg_physical_identity
                elif match 'extension functionality probe'; then code=fixture_extension_probe_mismatch
                elif match 'extension set|third-party extension|extension SQL receipt'; then code=fixture_extension_version_or_inventory
                elif match 'PG extension|extension.*operation'; then code=fixture_extension_create_or_probe
                elif match 'exclusive|owner|shared|reserved|unreserved|compose'; then code=fixture_resource_isolation
                elif match 'startup exited'; then code=fixture_docker_start_failed
                elif match 'owned loopback PG SQL'; then code=fixture_pg_sql_failed
                elif match 'not bound|image changed|PG image|fixture source'; then code=fixture_image_binding
                fi ;;
            fixture_migrations)
                if match 'native strict migration failed'; then code=fixture_strict_migrator_failed
                elif match 'clean 397|migration.*differs'; then code=fixture_migration_binding
                elif match 'fixture C2G runtime ACL'; then code=fixture_c2g_runtime_acl
                elif match 'owned PG migration prerequisite SQL|ownership|PG target identity'; then code=fixture_migration_sql_admission
                fi ;;
            fixture_reset)
                if match 'native strict migration failed'; then code=fixture_strict_migrator_failed
                elif match 'owned PG target identity changed|system identifier'; then code=fixture_pg_physical_identity
                elif match 'owned fixture reset SQL|outside fixture database names|PG target identity'; then code=fixture_migration_sql_admission
                elif match 'not clean 413|rehearsed fixture migration state'; then code=fixture_migration_binding
                elif match 'projector role|fixture login role|pristine|rehearsal projector'; then code=fixture_receipt_missing_or_invalid
                fi ;;
            backend_host_policy) code=live_host_policy_unavailable ;;
            live_wheels) code=live_python_requirements_failed ;;
            live_renderer_contract) code=live_renderer_contract_failed ;;
            live_receipt) code=live_receipt_failed ;;
            live_readiness)
                if match '^PG30_PHASE1_LIVE_REFUSED stage=(host|loopback_policy)$'; then code=live_host_policy_unavailable
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=fixture_binding$'; then code=live_fixture_binding_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=pg_roles$'; then code=live_pg_roles_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=scoped_pg$'; then code=live_scoped_pg_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=release_ownership$'; then code=live_release_ownership_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=loopback_garage$'; then code=live_garage_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=loopback_backend$'; then code=live_backend_launch_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=readyz$'; then code=live_readyz_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=live_binding$'; then code=live_identity_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=c2g_cutover$'; then code=live_c2g_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=live_fixture_tokens$'; then code=live_tokens_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=fixed_short$'; then code=live_fixed_short_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=fixed_formal$'; then code=live_fixed_formal_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=bluegreen_gate$'; then code=live_bluegreen_gate_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=baseline_membership$'; then code=live_baseline_membership_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=baseline_diagnostic$'; then code=live_baseline_diagnostic_failed
                elif match '^PG30_PHASE1_LIVE_REFUSED stage=receipt$'; then code=live_receipt_failed
                fi ;;
        esac
    fi
    printf '%s\n' "$code"
}

# Do not use 'if command' directly for functions with internal set -e. Each
# guarded helper/command below is a separate process; always retain its exact rc.
pg30_capture() {
    local stage=$1 log=$2 rc reason
    shift 2
    pg30_mark "$stage" START 0 not_finished
    if "$@" > "$log" 2>&1; then
        pg30_mark "$stage" PASS 0 ok
    else
        rc=$?
        reason=$(pg30_classify "$stage" "$log")
        # Classify the actual make log, never copy its contents into evidence.
        local nested='' detail
        case "$stage" in
            baseline_release) nested="$(dirname "$log")/backend-out/build.log" ;;
            wip_release)
                nested="$(dirname "$log")/wip-green/build"
                [[ -d $nested ]] || nested="$(dirname "$log")/wip-blue/build"
                nested="$nested/build.log" ;;
        esac
        if [[ -f "$nested" && ! -L "$nested" ]]; then
            detail=$(pg30_classify "$stage" "$nested")
            case "$reason" in
                unclassified_in_stage|build_make_failed)
                    [[ "$detail" == unclassified_in_stage ]] || reason=$detail ;;
            esac
        fi
        pg30_mark "$stage" FAIL "$rc" "$reason"
        return "$rc"
    fi
}
