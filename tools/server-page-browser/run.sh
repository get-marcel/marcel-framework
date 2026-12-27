#!/usr/bin/env bash
set -euo pipefail

FIXTURE_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$FIXTURE_DIR/../.." && pwd)"
OUTPUT_DIR="$(mktemp -d -t marcel-server-page-browser-XXXXXX)"
trap 'rm -rf "$OUTPUT_DIR"' EXIT

"$REPO_ROOT/scripts/sbt.sh" serverPageBrowser/fastLinkJS
cp "$REPO_ROOT/framework/jvm/resources/marcel-ui/runtime.js" "$OUTPUT_DIR/ui-runtime.js"
cp "$REPO_ROOT/target/server-page-browser/main.js" "$OUTPUT_DIR/fixture.js"
cp "$FIXTURE_DIR/index.html" "$FIXTURE_DIR/driver.js" "$OUTPUT_DIR/"

if [ -n "${CHROME_BIN:-}" ]; then
  CHROME="$CHROME_BIN"
elif [ -x "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" ]; then
  CHROME="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
elif command -v google-chrome >/dev/null 2>&1; then
  CHROME="$(command -v google-chrome)"
elif command -v chromium >/dev/null 2>&1; then
  CHROME="$(command -v chromium)"
else
  echo "Set CHROME_BIN to a Chrome or Chromium executable." >&2
  exit 1
fi

node --experimental-strip-types "$REPO_ROOT/tools/native-input-feedback-browser/chrome.ts" \
  --fixture "$CHROME" "$OUTPUT_DIR"
