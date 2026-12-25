#!/usr/bin/env bash
set -euo pipefail

FIXTURE_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$FIXTURE_DIR/../.." && pwd)"
OUTPUT_DIR="${PAGE_MODEL_BROWSER_OUTPUT_DIR:-$(mktemp -d -t marcel-page-model-browser-XXXXXX)}"
mkdir -p "$OUTPUT_DIR"
PORT="${PAGE_MODEL_BROWSER_PORT:-18765}"
SERVER_PID=""
CHROME_PID=""

cleanup() {
  if [ -n "$SERVER_PID" ]; then
    kill "$SERVER_PID" 2>/dev/null || true
    wait "$SERVER_PID" 2>/dev/null || true
  fi
  if [ -n "$CHROME_PID" ]; then
    kill "$CHROME_PID" 2>/dev/null || true
  fi
  if [ -z "${PAGE_MODEL_BROWSER_OUTPUT_DIR:-}" ]; then
    rm -rf "$OUTPUT_DIR"
  fi
}
trap cleanup EXIT

"$REPO_ROOT/scripts/sbt.sh" pageModelNavigationBrowser/fastLinkJS
cp "$REPO_ROOT/framework/jvm/resources/marcel-ui/runtime.js" "$OUTPUT_DIR/ui-runtime.js"
cp "$REPO_ROOT/target/page-model-navigation-browser/main.js" "$OUTPUT_DIR/fixture.js"

cp "$FIXTURE_DIR/index.html" "$FIXTURE_DIR/boot.js" "$FIXTURE_DIR/driver.js" "$OUTPUT_DIR/"
node --experimental-strip-types "$FIXTURE_DIR/server.ts" "$OUTPUT_DIR" "$PORT" >"$OUTPUT_DIR/server.log" 2>&1 &
SERVER_PID=$!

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

"$CHROME" \
  --headless=new \
  --disable-gpu \
  --disable-background-networking \
  --disable-component-update \
  --user-data-dir="$OUTPUT_DIR/chrome-profile" \
  --dump-dom \
  --virtual-time-budget=15000 \
  "http://127.0.0.1:$PORT/" \
  >"$OUTPUT_DIR/dom.html" \
  2>"$OUTPUT_DIR/chrome.log" &
CHROME_PID=$!

for ((attempt = 0; attempt < 300; attempt++)); do
  if grep -q -F 'data-status="passed"' "$OUTPUT_DIR/dom.html"; then
    break
  fi
  if grep -q -F 'data-status="failed"' "$OUTPUT_DIR/dom.html"; then
    break
  fi
  if ! kill -0 "$CHROME_PID" 2>/dev/null; then
    wait "$CHROME_PID" || true
    CHROME_PID=""
    break
  fi
  sleep 0.1
done

if [ -n "$CHROME_PID" ]; then
  kill "$CHROME_PID" 2>/dev/null || true
  wait "$CHROME_PID" 2>/dev/null || true
  CHROME_PID=""
fi

DOM="$(cat "$OUTPUT_DIR/dom.html")"

EXPECTED_CREATED="created=room=room-created;player=player-created;label=restored;page=Room;epoch=3;snapshot=true;auth=Anonymous;pendingRoute=;entered=Home,Room"
EXPECTED_URL="url=http://127.0.0.1:$PORT/rooms/room-created/player-created"
EXPECTED_STARTUP="startup=page=Home;epoch=1;snapshot=false;auth=Validating;pendingRoute=rooms/room-created/player-created;entered="
EXPECTED_RESTORED="restored=room=room-created;player=player-created;label=restored;page=Room;epoch=2;snapshot=true;auth=Anonymous;pendingRoute=;entered=Room"
EXPECTED_RELOADS="reloads=1"

for expected in \
  "$EXPECTED_CREATED" \
  "$EXPECTED_URL" \
  "$EXPECTED_STARTUP" \
  "$EXPECTED_RESTORED" \
  "$EXPECTED_RELOADS"; do
  if [[ "$DOM" != *"$expected"* ]]; then
    echo "$DOM" >&2
    echo "Missing browser observation: $expected" >&2
    echo "Chrome log:" >&2
    cat "$OUTPUT_DIR/chrome.log" >&2
    echo "Server log:" >&2
    cat "$OUTPUT_DIR/server.log" >&2
    exit 1
  fi
done

echo "$EXPECTED_CREATED"
echo "$EXPECTED_URL"
echo "$EXPECTED_STARTUP"
echo "$EXPECTED_RESTORED"
echo "$EXPECTED_RELOADS"
