#!/usr/bin/env bash
# Upgrade the existing backend and Admin from one reviewed Compose model.
set +x +v
set -euo pipefail
umask 077

here="$(CDPATH='' cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
die() { printf 'Compose upgrade blocked: %s\n' "$*" >&2; exit 1; }

usage() {
  cat <<'EOF'
Usage: bash upgrade-compose.sh [--fingerprint] [--site-compose]
       [--project-name NAME] [--env-file FILE] [--profile NAME]...
       [--gateway-profile prod-turn|prod-sni] [--compose-file FILE]...

Run from deploy/. For a site deployment pass the rendered business policy
as the first --compose-file. Supply the same ordered overlays and active
profiles as the existing deployment. Root Compose includes prod by default.
--fingerprint prints the review digest without pulling or starting images.
Upgrades require an operator-reviewed IMBOY_DEPLOYMENT_EVIDENCE_FILE.
EOF
}

parse_options() {
  while [ "$#" -gt 0 ]; do
    case "$1" in
      --fingerprint) fingerprint_only=1; shift ;;
      --site-compose) layout=site; shift ;;
      --help|-h) usage; exit 0 ;;
      --project-name|--env-file|--profile|--gateway-profile|--compose-file)
        [ "$#" -ge 2 ] && [ -n "$2" ] || die "expected a value for $1"
        case "$1" in
          --project-name) project_name="$2" ;;
          --env-file) env_file="$2" ;;
          --profile) profile_options+=("$2") ;;
          --gateway-profile) gateway_profile="$2" ;;
          --compose-file) overlays+=("$2") ;;
        esac
        shift 2 ;;
      *) die "unknown option: $1" ;;
    esac
  done
}

configure_compose() {
  local file profile
  if [ "$layout" = root ]; then
    base=../docker-compose.yml
    backend=prod_imboy_backend
    admin=prod_imboy_admin
    project_name="${project_name:-${IMBOY_DEPLOY_PROJECT:-imboy}}"
    case "$gateway_profile" in
      prod) export IMBOY_PROD_DEFAULT_GATEWAY_PROFILE=prod ;;
      prod-turn|prod-sni)
        export IMBOY_PROD_DEFAULT_GATEWAY_PROFILE=prod-default-gateway
        profile_options=("$gateway_profile" ${profile_options[@]+"${profile_options[@]}"}) ;;
      *) die 'unsupported root gateway profile' ;;
    esac
    profile_options=(prod ${profile_options[@]+"${profile_options[@]}"})
  else
    base=docker-compose.prod.yml
    backend=imboy_backend
    admin=imboy_admin
    [ "$gateway_profile" = prod ] || die 'site layout uses its own gateway overlays'
    [ "${#overlays[@]}" -gt 0 ] || die 'site layout requires the rendered business policy overlay'
    gateway_profile=site
  fi

  project_dir="$(CDPATH='' cd "$(dirname "$base")" && pwd -P)"
  sources=("$base" ${overlays[@]+"${overlays[@]}"})
  options=(--project-directory "$project_dir" --env-file "$env_file")
  if [ -n "$project_name" ]; then options+=(--project-name "$project_name"); fi
  for file in "${sources[@]}"; do
    [ -r "$file" ] && [ -f "$file" ] || die 'Compose source missing or unreadable'
    options+=(-f "$file")
  done
  [ -r "$env_file" ] && [ -f "$env_file" ] || die 'Compose environment file missing or unreadable'
  for profile in ${profile_options[@]+"${profile_options[@]}"}; do
    [[ "$profile" =~ ^[a-zA-Z0-9][a-zA-Z0-9_.-]*$ ]] || die 'invalid Compose profile name'
    options+=(--profile "$profile")
  done
}

source_stamp() {
  local file
  for file in "${sources[@]}"; do openssl dgst -sha256 <"$file" || return 1; done
}

render_reviewed_model() {
  local before after profile
  before="$(source_stamp)" || die 'cannot read Compose sources'
  active_profiles=""
  profiles_unknown=0
  # Compose gives explicit --profile values precedence over COMPOSE_PROFILES.
  for profile in ${profile_options[@]+"${profile_options[@]}"}; do
    active_profiles="${active_profiles:+$active_profiles,}$profile"
  done
  if [ -z "$active_profiles" ]; then
    # Keep dotenv values out of logs. Parse only the effective profile list.
    if ! active_profiles="$(docker compose "${options[@]}" config --environment 2>/dev/null |
      sed -n 's/^COMPOSE_PROFILES=//p')"; then
      # Older Compose versions cannot list the effective environment. Accept
      # an empty profile list only if reopening produces the identical model.
      active_profiles=""
      profiles_unknown=1
    fi
  fi
  if [ -n "$active_profiles" ]; then
    [[ "$active_profiles" =~ ^[a-zA-Z0-9][a-zA-Z0-9_.-]*(,[a-zA-Z0-9][a-zA-Z0-9_.-]*)*$ ]] \
      || die 'invalid COMPOSE_PROFILES in effective environment'
  fi
  docker compose "${options[@]}" config --format json >"$rendered" 2>/dev/null \
    || die 'cannot render the selected Compose model'
  fingerprint="$(bash "$here/validate-deployment-evidence.sh" fingerprint \
    "$layout" "$gateway_profile" "$active_profiles" "$backend" "${sources[@]}" <"$rendered")" \
    || die 'cannot fingerprint the selected Compose model'
  after="$(source_stamp)" || die 'cannot recheck Compose sources'
  [ "$before" = "$after" ] || die 'Compose sources changed during review'
}

freeze_compose_model() {
  local name profile
  name="$(jq -er --arg backend "$backend" --arg admin "$admin" '
    select(.services | has($backend) and has($admin)) | .name | select(type == "string" and length > 0)
  ' "$rendered" 2>/dev/null)" || die 'reviewed model is missing the backend or Admin service'
  # Compose config writes escaped interpolation into its resolved output.
  # Copy it verbatim, then require equality of the entire reopened model.
  cp "$rendered" "$frozen" || die 'cannot freeze the reviewed Compose model'
  frozen_options=(--project-directory "$project_dir" --project-name "$name" --env-file "$scratch/empty.env" -f "$frozen")
  IFS=, read -r -a all_profiles <<<"$active_profiles"
  for profile in ${all_profiles[@]+"${all_profiles[@]}"}; do frozen_options+=(--profile "$profile"); done
  # Selection is explicit for the frozen file. Ignore the old env profile list.
  export COMPOSE_PROFILES='' COMPOSE_REMOVE_ORPHANS=false
  if ! docker compose "${frozen_options[@]}" config --format json >"$scratch/reopened.json" 2>/dev/null ||
    ! jq -e -s 'length == 2 and .[0] == .[1]' "$rendered" "$scratch/reopened.json" >/dev/null 2>&1; then
    if [ "$profiles_unknown" = 1 ]; then die 'specify every active profile with --profile and review the model again'; fi
    die 'reopened Compose model differs from the reviewed model'
  fi
}

layout=root
gateway_profile=prod
project_name=""
env_file=.env
fingerprint_only=0
overlays=()
profile_options=()
parse_options "$@"
for tool in jq openssl docker; do command -v "$tool" >/dev/null || die "required command missing: $tool"; done

# Check materials before even invoking Docker's read-only renderer.
if [ "$fingerprint_only" = 0 ]; then
  evidence="${IMBOY_DEPLOYMENT_EVIDENCE_FILE:-}"
  case "$evidence" in /*) ;; *) die 'use an absolute IMBOY_DEPLOYMENT_EVIDENCE_FILE';; esac
  reviewed="$(bash "$here/validate-deployment-evidence.sh" review "$evidence")" \
    || die 'reviewed materials are missing or invalid'
fi
configure_compose
scratch="$(mktemp -d "${TMPDIR:-/tmp}/imboy-compose-upgrade.XXXXXXXX")" || die 'cannot create private Compose workspace'
trap 'rm -rf -- "$scratch"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
rendered="$scratch/resolved.json"
frozen="$scratch/frozen.json"
: >"$scratch/empty.env"

render_reviewed_model
if [ "$fingerprint_only" = 1 ]; then
  freeze_compose_model
  printf '%s\n' "$fingerprint"
  exit 0
fi
[ "$fingerprint" = "$reviewed" ] || die 'resolved deployment differs from the operator-reviewed scope'
freeze_compose_model
services="$(docker compose "${frozen_options[@]}" ps --all --services "$backend" "$admin" 2>/dev/null)" \
  || die 'cannot verify the existing Compose project'
if ! grep -Fxq -- "$backend" <<<"$services" || ! grep -Fxq -- "$admin" <<<"$services"; then
  die 'the reviewed project does not contain the existing backend and Admin containers'
fi
# Pull, preparation and startup receive the same frozen model. Do not start
# or recreate dependencies such as PostgreSQL as a side effect of upgrading.
docker compose "${frozen_options[@]}" pull "$backend" "$admin"
bash "$here/prepare-backend-runtime.sh" "${frozen_options[@]}"
docker compose "${frozen_options[@]}" up -d --no-deps "$backend" "$admin"
