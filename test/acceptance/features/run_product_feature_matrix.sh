#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
WORKSPACE="$(cd "$ROOT/.." && pwd)"
PRESET="${1:-}"
umask 077
EVIDENCE_DIR="${FEATURE_EVIDENCE_DIR:-${XDG_STATE_HOME:-$HOME/.local/state}/imboy/feature-composition/$(date -u +%Y%m%dT%H%M%SZ)-$$}"
# Reject repository-local reports before acquiring resources or changing sources.
python3 - "$ROOT/scripts/checks/features" "$EVIDENCE_DIR" <<'PY_CHECK_OUTPUT'
import sys
from pathlib import Path
sys.path.insert(0, sys.argv[1])
from verify_product_feature_artifacts import ArtifactError, validate_output_path
try:
    validate_output_path(Path(sys.argv[2]) / "matrix.json")
except ArtifactError as error:
    print(f"product feature matrix: {error}", file=sys.stderr)
    raise SystemExit(2)
PY_CHECK_OUTPUT
FLUTTER_PLUGIN_METADATA="$WORKSPACE/imboyapp/.flutter-plugins-dependencies"
FLUTTER_PLUGIN_METADATA_EXISTED=0
FLUTTER_PLUGIN_REGISTRANT="$WORKSPACE/imboyapp/android/app/src/main/java/io/flutter/plugins/GeneratedPluginRegistrant.java"
FLUTTER_PLUGIN_REGISTRANT_EXISTED=0
SNAPSHOT_READY=0
LOCK_DIR="${TMPDIR:-/tmp}/imboy-product-feature-matrix.$(id -u).lock"

GENERATED_FILES=(
  "$ROOT/include/generated/imboy_product_features.hrl"
  "$ROOT/include/generated/imboy_product_features_erlc.mk"
  "$WORKSPACE/imboyapp/lib/app_core/feature_flags/generated_product_features.dart"
  "$WORKSPACE/imboyapp/lib/config/router/generated_product_feature_routes.dart"
  "$WORKSPACE/imboyapp/lib/app_core/feature_flags/generated_channel_order_widget.dart"
  "$WORKSPACE/imboyadmin/src/generated/productFeatures.ts"
  "$WORKSPACE/imboyadmin/src/generated/generatedFeatureComposition.tsx"
  "$WORKSPACE/imboyapp/android/app/product-features.properties"
  "$WORKSPACE/imboyapp/android/app/src/debug/AndroidManifest.xml"
  "$WORKSPACE/imboyapp/android/app/src/profile/AndroidManifest.xml"
  "$WORKSPACE/imboyapp/android/app/src/release/AndroidManifest.xml"
)

SNAPSHOT_DIR="$(mktemp -d "${TMPDIR:-/tmp}/imboy-feature-matrix.XXXXXX")"

if ! mkdir "$LOCK_DIR" 2>/dev/null; then
  echo "product feature matrix already running or stale lock exists: $LOCK_DIR" >&2
  rmdir "$SNAPSHOT_DIR"
  exit 75
fi

restore_generated() {
  local status=$?
  local file rel restore_failed=0
  trap - EXIT
  if [[ "$SNAPSHOT_READY" -ne 1 ]]; then
    rm -rf "$SNAPSHOT_DIR"
    rmdir "$LOCK_DIR" || status=74
    exit "$status"
  fi
  set +e
  for file in "${GENERATED_FILES[@]}"; do
    rel="${file#/}"
    cp -p "$SNAPSHOT_DIR/$rel" "$file" || restore_failed=1
  done
  rel="${FLUTTER_PLUGIN_METADATA#/}"
  if [[ "$FLUTTER_PLUGIN_METADATA_EXISTED" -eq 1 ]]; then
    cp -p "$SNAPSHOT_DIR/$rel" "$FLUTTER_PLUGIN_METADATA" || restore_failed=1
  else
    rm -f "$FLUTTER_PLUGIN_METADATA" || restore_failed=1
  fi
  rel="${FLUTTER_PLUGIN_REGISTRANT#/}"
  if [[ "$FLUTTER_PLUGIN_REGISTRANT_EXISTED" -eq 1 ]]; then
    cp -p "$SNAPSHOT_DIR/$rel" "$FLUTTER_PLUGIN_REGISTRANT" || restore_failed=1
  else
    rm -f "$FLUTTER_PLUGIN_REGISTRANT" || restore_failed=1
  fi
  if [[ "$restore_failed" -ne 0 ]]; then
    echo "generated-file restore failed; snapshot retained: $SNAPSHOT_DIR" >&2
    status=74
  else
    rm -rf "$SNAPSHOT_DIR"
  fi
  rmdir "$LOCK_DIR" || status=74
  exit "$status"
}

trap restore_generated EXIT
for file in "${GENERATED_FILES[@]}"; do
  [[ -f "$file" ]] || { echo "missing generated file: $file" >&2; exit 2; }
  rel="${file#/}"
  mkdir -p "$SNAPSHOT_DIR/$(dirname "$rel")"
  cp -p "$file" "$SNAPSHOT_DIR/$rel"
done
if [[ -f "$FLUTTER_PLUGIN_METADATA" ]]; then
  rel="${FLUTTER_PLUGIN_METADATA#/}"
  mkdir -p "$SNAPSHOT_DIR/$(dirname "$rel")"
  cp -p "$FLUTTER_PLUGIN_METADATA" "$SNAPSHOT_DIR/$rel"
  FLUTTER_PLUGIN_METADATA_EXISTED=1
fi
if [[ -f "$FLUTTER_PLUGIN_REGISTRANT" ]]; then
  rel="${FLUTTER_PLUGIN_REGISTRANT#/}"
  mkdir -p "$SNAPSHOT_DIR/$(dirname "$rel")"
  cp -p "$FLUTTER_PLUGIN_REGISTRANT" "$SNAPSHOT_DIR/$rel"
  FLUTTER_PLUGIN_REGISTRANT_EXISTED=1
fi
SNAPSHOT_READY=1

case "$PRESET" in
  base-only) MANIFEST="$ROOT/test/fixtures/product_features/base-only.json" ;;
  full-selected) MANIFEST="$ROOT/config/product-feature-manifest.json" ;;
  overseas_baseline)
    MANIFEST="$ROOT/config/product-feature-manifests/overseas_baseline.json"
    [ -f "$MANIFEST" ] || { echo "overseas_baseline preset is not available yet" >&2; exit 2; }
    ;;
  agent_hub)
    MANIFEST="$ROOT/config/product-feature-manifests/agent_hub.json"
    [ -f "$MANIFEST" ] || { echo "agent_hub preset is not available yet" >&2; exit 2; }
    ;;
  phase1_delivery)
    MANIFEST="$ROOT/config/product-feature-manifests/phase1_delivery.json"
    [ -f "$MANIFEST" ] || { echo "phase1_delivery preset is not available yet" >&2; exit 2; }
    ;;
  *) echo "usage: $0 {base-only|full-selected|overseas_baseline|agent_hub|phase1_delivery}" >&2; exit 2 ;;
esac

python3 "$ROOT/scripts/checks/features/generate_product_features.py" --manifest "$MANIFEST"

# 每档独立干净构建：清除上一档的 ebin/test beam、feature-test-ebin、beam-cache
# 与同版本 release，避免跨档残留污染 relx 装配与物理裁剪断言。
make -C "$ROOT" profile-clean
make -C "$ROOT" eunit t=feature_route_http_tests
make -C "$ROOT" rel
(cd "$WORKSPACE/imboyapp" && \
  rm -f android/app/src/main/java/io/flutter/plugins/GeneratedPluginRegistrant.java && \
  flutter --suppress-analytics pub get --offline && \
  flutter --suppress-analytics build apk --release --target-platform android-arm64 --config-only && \
  flutter --suppress-analytics build apk --release --target-platform android-arm64 --no-pub)
(cd "$WORKSPACE/imboyadmin" && bun run build)

BACKEND_BEAM="$(find "$ROOT/_rel/imboy/lib" -path '*/ebin/imboy_feature.beam' -print | sort | tail -1)"
python3 "$ROOT/scripts/checks/features/verify_product_feature_artifacts.py" \
  --manifest "$MANIFEST" \
  --backend-beam "$BACKEND_BEAM" \
  --flutter-apk "$WORKSPACE/imboyapp/build/app/outputs/flutter-apk/app-release.apk" \
  --admin-dist "$WORKSPACE/imboyadmin/dist" \
  --output "$EVIDENCE_DIR/$PRESET.json"
