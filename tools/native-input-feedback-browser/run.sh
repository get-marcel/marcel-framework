#!/usr/bin/env bash
set -euo pipefail

FIXTURE_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$FIXTURE_DIR/../.." && pwd)"
source "$REPO_ROOT/tools/browser-check.sh"
OUTPUT_DIR="${NATIVE_FEEDBACK_BROWSER_OUTPUT_DIR:-$(mktemp -d -t marcel-native-feedback-browser-XXXXXX)}"
mkdir -p "$OUTPUT_DIR"

cleanup() {
  if [ -z "${NATIVE_FEEDBACK_BROWSER_OUTPUT_DIR:-}" ]; then
    rm -rf "$OUTPUT_DIR"
  fi
}
trap cleanup EXIT

"$REPO_ROOT/scripts/sbt.sh" nativeInputFeedbackBrowser/fastLinkJS
cp "$REPO_ROOT/framework/jvm/resources/marcel-ui/runtime.js" "$OUTPUT_DIR/ui-runtime.js"
cp "$REPO_ROOT/target/native-input-feedback-browser/main.js" "$OUTPUT_DIR/fixture.js"

cp "$FIXTURE_DIR/index.html" "$OUTPUT_DIR/"
strip_types "$OUTPUT_DIR" "$FIXTURE_DIR/driver.ts"

CHROME="$(chrome_path)"

if ! node --experimental-strip-types "$FIXTURE_DIR/chrome.ts" --fixture "$CHROME" "$OUTPUT_DIR"; then
  echo "Rendered DOM:" >&2
  cat "$OUTPUT_DIR/dom.html" >&2 || true
  echo "Chrome log:" >&2
  cat "$OUTPUT_DIR/chrome.log" >&2 || true
  exit 1
fi

mkdir -p "$OUTPUT_DIR/cleanup-check"
if ! node --experimental-strip-types "$FIXTURE_DIR/chrome.ts" --check-cleanup "$CHROME" \
  "$OUTPUT_DIR/cleanup-check"; then
  echo "Chrome log:" >&2
  cat "$OUTPUT_DIR/cleanup-check/chrome.log" >&2 || true
  exit 1
fi
