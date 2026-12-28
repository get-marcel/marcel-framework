#!/usr/bin/env bash
set -euo pipefail

FIXTURE_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$FIXTURE_DIR/../.." && pwd)"
source "$REPO_ROOT/tools/browser-check.sh"
OUTPUT_DIR="$(mktemp -d -t marcel-server-page-browser-XXXXXX)"
trap 'rm -rf "$OUTPUT_DIR"' EXIT

"$REPO_ROOT/scripts/sbt.sh" serverPageBrowser/fastLinkJS
cp "$REPO_ROOT/framework/jvm/resources/marcel-ui/runtime.js" "$OUTPUT_DIR/ui-runtime.js"
cp "$REPO_ROOT/target/server-page-browser/main.js" "$OUTPUT_DIR/fixture.js"
cp "$FIXTURE_DIR"/*.html "$OUTPUT_DIR/"
strip_types "$OUTPUT_DIR" "$FIXTURE_DIR"/*.ts

CHROME="$(chrome_path)"

node --experimental-strip-types "$REPO_ROOT/tools/native-input-feedback-browser/chrome.ts" \
  --fixture "$CHROME" "$OUTPUT_DIR"
