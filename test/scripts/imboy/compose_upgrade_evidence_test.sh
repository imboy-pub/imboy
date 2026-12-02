#!/usr/bin/env bash
# Real Compose parsing of synthetic inputs. All daemon-facing actions are mocks.
set -euo pipefail
umask 077
root="$(CDPATH='' cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd -P)"
real_compose="${1:-}"
real_docker=""
if [ -n "$real_compose" ]; then
  [[ "$real_compose" = /* && -x "$real_compose" ]] || exit 2
else
  real_docker="$(command -v docker)" || { printf 'Docker CLI required for local Compose rendering\n' >&2; exit 2; }
  [[ "$real_docker" = /* && -x "$real_docker" ]] || exit 2
fi
scratch="$(mktemp -d "${TMPDIR:-/tmp}/imboy-compose-upgrade-test.XXXXXXXX")"
trap 'rm -rf -- "$scratch"' EXIT
mkdir "$scratch/deploy" "$scratch/bin"
cp "$root/deploy/"{upgrade-compose.sh,validate-deployment-evidence.sh,deployment-evidence.jq} "$scratch/deploy/"
export REAL_COMPOSE="$real_compose" REAL_DOCKER="$real_docker" MOCK_LOG="$scratch/calls"
export PATH="$scratch/bin:$PATH"
unset COMPOSE_PROFILES COMPOSE_PROJECT_NAME IMBOY_DEPLOY_PROJECT
# shellcheck disable=SC2016 # The test passes these literal characters through Compose twice.
export TEST_LITERAL='synthetic${UNSET_VALUE}$$literal'

cat >"$scratch/bin/docker" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
[ "$1" = compose ]; shift
source_file=""
arguments=("$@")
while [ "$#" -gt 0 ]; do
  case "$1" in
    --project-directory|--project-name|--env-file|--profile) shift 2 ;;
    -f) source_file="$2"; shift 2 ;;
    config)
      printf 'config\n' >>"$MOCK_LOG"
      if [ "${MOCK_COMPOSE_NO_ENVIRONMENT:-0}" = 1 ] && [ "${2:-}" = --environment ]; then exit 2; fi
      if [ -n "$REAL_COMPOSE" ]; then exec "$REAL_COMPOSE" "${arguments[@]}"; fi
      exec "$REAL_DOCKER" compose "${arguments[@]}" ;;
    ps)
      [ "$#" -eq 5 ] && [ "$2" = --all ] && [ "$3" = --services ] || exit 99
      printf '%s\n' "$4"
      if [ "${MOCK_MISSING_SERVICE:-0}" != 1 ]; then printf '%s\n' "$5"; fi
      exit 0 ;;
    pull|up)
      [ "${COMPOSE_REMOVE_ORPHANS:-}" = false ] || exit 98
      digest="$(openssl dgst -sha256 -r <"$source_file")"
      printf '%s|%s|%s|%s\n' "$1" "$source_file" "${digest%% *}" "$*" >>"$MOCK_LOG"
      exit 0 ;;
    *) exit 99 ;;
  esac
done
exit 99
EOF
cat >"$scratch/deploy/prepare-backend-runtime.sh" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
while [ "$#" -gt 0 ]; do
  case "$1" in
    -f)
      digest="$(openssl dgst -sha256 -r <"$2")"
      printf 'prepare|%s|%s\n' "$2" "${digest%% *}" >>"$MOCK_LOG"
      exit 0 ;;
    --project-directory|--project-name|--env-file|--profile) shift 2 ;;
    *) exit 99 ;;
  esac
done
exit 99
EOF
chmod +x "$scratch/bin/docker"

cat >"$scratch/docker-compose.yml" <<'EOF'
name: imboy
services:
  prod_imboy_backend:
    profiles: [prod]
    image: registry.invalid/backend:qa@sha256:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
    environment:
      IMBOY_PRODUCT_PROFILE: ${TEST_POLICY:-standard}
      IMBOY_GARAGE_ENDPOINT: ${TEST_ENDPOINT:-https://qa.invalid}
      TEST_LITERAL: ${TEST_LITERAL}
  prod_imboy_admin:
    profiles: [prod]
    image: registry.invalid/admin:qa@sha256:bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
  prod_imboy_pg18:
    profiles: [prod]
    image: registry.invalid/pg:qa@sha256:cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
  auxiliary:
    profiles: [extra]
    image: registry.invalid/aux:qa@sha256:dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd
EOF
sed 's/prod_imboy_/imboy_/g' "$scratch/docker-compose.yml" | sed '/profiles: \[prod\]/d' >"$scratch/deploy/docker-compose.prod.yml"
cat >"$scratch/deploy/business-policy.yml" <<'EOF'
services:
  imboy_backend:
    environment:
      IMBOY_FEATURE_CHANNEL: "true"
EOF
cd "$scratch/deploy"
: >.env
export IMBOY_DEPLOYMENT_EVIDENCE_FILE="$scratch/evidence.json"

run_upgrade() { bash ./upgrade-compose.sh "$@" >"$scratch/stdout" 2>"$scratch/stderr"; }
reject() {
  local expected="$1"; shift
  : >"$MOCK_LOG"
  if run_upgrade "$@"; then printf 'unexpected pass: %s\n' "$expected" >&2; exit 1; fi
  grep -F -- "$expected" "$scratch/stderr" >/dev/null
  if grep -Eq '^(pull|prepare|up)\|' "$MOCK_LOG"; then
    printf 'a rejected upgrade performed a deployment action\n' >&2
    exit 1
  fi
}

write_evidence() {
  local digest="$1" due="$2"
  printf '%s\n' 'isolated synthetic approval material' >"$scratch/material.txt"
  local hash
  hash="$(openssl dgst -sha256 -r <"$scratch/material.txt")"
  jq -n --arg hash "${hash%% *}" --arg digest "$digest" --arg due "$due" '
    {schema_version: 1, operating_scope: "isolated synthetic approval", deployment_sha256: $digest,
     reviews: (["app_filing", "channel_materials", "content_service_license", "cross_border_arrangement",
       "graded_protection", "operating_license", "privacy_compliance_audit", "privacy_impact_assessment",
       "public_security_filing", "security_assessment", "website_filing"] |
     map({key: ., value: {
       status: (if . == "security_assessment" then "READY" else "NOT_APPLICABLE_WITH_BASIS" end),
       basis: "synthetic fixture", responsible_party: "fixture operator", verified_on: "2000-01-01",
       review_due_on: $due, material_valid_until: null,
       evidence_path: "material.txt", evidence_sha256: $hash
     }}) | from_entries)}' >"$IMBOY_DEPLOYMENT_EVIDENCE_FILE"
}

pass_upgrade() {
  local backend="$1" admin="$2"; shift 2
  : >"$MOCK_LOG"
  run_upgrade "$@" || { cat "$scratch/stderr" >&2; exit 1; }
  actions="$(grep -E '^(pull|prepare|up)\|' "$MOCK_LOG")"
  [ "$(wc -l <<<"$actions" | tr -d ' ')" -eq 3 ]
  frozen="$(cut -d '|' -f 2,3 <<<"$actions" | sort -u)"
  [ "$(wc -l <<<"$frozen" | tr -d ' ')" -eq 1 ]
  [ ! -e "${frozen%|*}" ]
  [ "$(cut -d '|' -f 1 <<<"$actions" | tr '\n' ' ')" = 'pull prepare up ' ]
  grep -F -- "|pull $backend $admin" <<<"$actions" >/dev/null
  grep -F -- "|up -d --no-deps $backend $admin" <<<"$actions" >/dev/null
}

reject 'reviewed materials are missing or invalid'
[ ! -s "$MOCK_LOG" ]
printf '%s\n' 'PASS missing evidence stops before Compose'

run_upgrade --fingerprint || { cat "$scratch/stderr" >&2; exit 1; }
root_digest="$(cat "$scratch/stdout")"
[[ "$root_digest" =~ ^[0-9a-f]{64}$ ]]
COMPOSE_PROFILES=extra run_upgrade --fingerprint
[ "$(cat "$scratch/stdout")" = "$root_digest" ]
run_upgrade --profile extra --fingerprint
[ "$(cat "$scratch/stdout")" != "$root_digest" ]
printf '%s\n' 'PASS explicit Compose profiles take precedence over environment profiles'
write_evidence "$root_digest" 2001-01-01
reject 'reviewed materials are missing or invalid'
[ ! -s "$MOCK_LOG" ]
printf '%s\n' 'PASS expired evidence stops before Compose'

write_evidence "$root_digest" 2099-12-31
printf '%s\n' 'changed attachment' >"$scratch/material.txt"
reject 'evidence attachment changed'
[ ! -s "$MOCK_LOG" ]
printf '%s\n' 'PASS changed material stops before Compose'
write_evidence "$root_digest" 2099-12-31

(
  export TEST_POLICY=audited
  reject 'resolved deployment differs from the operator-reviewed scope'
)
(
  export TEST_ENDPOINT=https://another.invalid
  reject 'resolved deployment differs from the operator-reviewed scope'
)
printf '%s\n' 'PASS policy and endpoint drift stop before deployment actions'

(
  export MOCK_MISSING_SERVICE=1
  reject 'the reviewed project does not contain the existing backend and Admin containers'
)
printf '%s\n' 'PASS missing existing target stops before pull, preparation or startup'

(export COMPOSE_REMOVE_ORPHANS=true; pass_upgrade prod_imboy_backend prod_imboy_admin)
printf '%s\n' 'PASS root upgrade reopens one frozen model and only updates backend and Admin'

site_options=(--site-compose --compose-file business-policy.yml)
run_upgrade --fingerprint "${site_options[@]}" || { cat "$scratch/stderr" >&2; exit 1; }
site_digest="$(cat "$scratch/stdout")"
[[ "$site_digest" =~ ^[0-9a-f]{64}$ && "$site_digest" != "$root_digest" ]]
COMPOSE_PROFILES=extra run_upgrade --fingerprint "${site_options[@]}"
[ "$(cat "$scratch/stdout")" != "$site_digest" ]
MOCK_COMPOSE_NO_ENVIRONMENT=1 run_upgrade --fingerprint "${site_options[@]}"
[ "$(cat "$scratch/stdout")" = "$site_digest" ]
MOCK_COMPOSE_NO_ENVIRONMENT=1 COMPOSE_PROFILES=extra \
  reject 'specify every active profile with --profile' --fingerprint "${site_options[@]}"
printf '%s\n' 'PASS older Compose fallback requires explicit profiles when implicit selection changes the model'
write_evidence "$site_digest" 2099-12-31
pass_upgrade imboy_backend imboy_admin "${site_options[@]}"
printf '%s\n' 'PASS site upgrade binds its business overlay and uses the frozen model'
