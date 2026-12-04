#!/usr/bin/env bash
# Verify the four production version tags have identical manifest digests in GHCR and Docker Hub.
set -euo pipefail
version="${1:?Usage: verify_dual_registry.sh VERSION}"
[[ "$version" =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)(-[0-9A-Za-z-]+(\.[0-9A-Za-z-]+)*)?$ ]] || { echo "invalid semver version" >&2; exit 2; }
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
[[ "$(cat "$root/VERSION")" = "$version" ]] || { echo "checked-out release VERSION mismatch" >&2; exit 1; }
command -v docker >/dev/null
components=(backend pg18 admin widget)
ghcr=ghcr.io/imboy-pub
hub=docker.io/imboy
receipt="${IMBOY_DUAL_REGISTRY_RECEIPT:-$root/dual-registry-receipt.json}"
rm -f -- "$receipt"
rows=()
for component in "${components[@]}"; do
  gh_ref="$ghcr/imboy-$component:$version"
  hub_ref="$hub/$component:$version"
  gh_digest="$(docker buildx imagetools inspect "$gh_ref" --format "{{.Manifest.Digest}}")"
  hub_digest="$(docker buildx imagetools inspect "$hub_ref" --format "{{.Manifest.Digest}}")"
  [[ "$gh_digest" =~ ^sha256:[0-9a-f]{64}$ ]] || { echo "invalid GHCR digest: $gh_ref" >&2; exit 1; }
  [[ "$hub_digest" = "$gh_digest" ]] || { echo "registry digest mismatch: $gh_ref ($gh_digest) != $hub_ref ($hub_digest)" >&2; exit 1; }
  rows+=("$component|$gh_ref|$hub_ref|$gh_digest")
  printf "PASS %s %s\n" "$component" "$gh_digest"
done
python3 - "$version" "$receipt" "${rows[@]}" <<'PY'
import datetime, json, sys
version, output, *rows = sys.argv[1:]
images = []
for row in rows:
    component, ghcr, hub, digest = row.split("|", 3)
    images.append({"component": component, "ghcr_ref": ghcr, "docker_hub_ref": hub, "digest": digest, "digest_match": True})
payload = {"schema_version": 1, "version": version, "verified_at_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(), "registries": ["ghcr.io/imboy-pub", "docker.io/imboy"], "images": images, "all_digests_match": len(images) == 4 and all(x["digest_match"] for x in images)}
if not payload["all_digests_match"]:
    raise SystemExit("incomplete registry verification")
with open(output, "w", encoding="utf-8") as handle:
    json.dump(payload, handle, indent=2)
    handle.write("\n")
PY
printf "PASS all four GHCR/Docker Hub version tags have identical manifest digests\nReceipt: %s\n" "$receipt"
