#!/usr/bin/env bash
# Builds the CLI assembly at <out>; a no-op while its sources are unchanged.
set -euo pipefail

OUT="${1:?output jar path required}"
CLI_DIR="$(cd "$(dirname "$0")" && pwd)"
FRAMEWORK_JAR="$CLI_DIR/.lib/marcel-framework-jvm.jar"
FP_FILE="$OUT.fingerprint"
TMP="${OUT%.jar}.tmp.jar"

bash "$CLI_DIR/ensure-framework-jar.sh"

# Keep this filter aligned with marcelCli's assembly source inputs.
fingerprint() {
  {
    cat "$CLI_DIR/.lib/.framework-fp"
    find "$CLI_DIR" \( -path "$CLI_DIR/test" -o -name '.*' \) -prune -o -type f -name '*.scala' -print \
      | LC_ALL=C sort | xargs shasum
  } | shasum | awk '{ print $1 }'
}

CUR="$(fingerprint)"
if [ -f "$OUT" ] && [ "$(cat "$FP_FILE" 2>/dev/null)" = "$CUR" ]; then
  echo "[build-assembly] $OUT is up to date" >&2
  exit 0
fi

mkdir -p "$(dirname "$OUT")"
rm -f "$TMP"
trap 'rm -f "$TMP"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
echo "[build-assembly] building $OUT" >&2
bash "$CLI_DIR/package-assembly.sh" "$FRAMEWORK_JAR" "$TMP"
mv -f "$TMP" "$OUT"
echo "$CUR" > "$FP_FILE"
