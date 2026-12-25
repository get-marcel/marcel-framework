#!/usr/bin/env bash
# Keep fixtures outside the repo; scala-cli scans .scala files with -Werror.
set -euo pipefail
cd "$(dirname "$0")/.."   # repo root

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
log() { echo "[smoke-assembly] $*" >&2; }

log "assembling marcel-cli.jar"
CLI_JAR="$WORK/marcel-cli.jar"
bash marcel-cli/build-assembly.sh "$CLI_JAR"

log "publishing the framework to ivy-local"
bash framework/scripts/framework-version.sh publish --dev --local

log "seeding fixture from the skeleton"
APP="$WORK/app"
mkdir -p "$APP"
cp -R framework/.skeleton/shared framework/.skeleton/jvm framework/.skeleton/js "$APP/"
bash framework/scripts/framework-version.sh render --dev "$APP"

log "running app snapshot via java -jar"
OUT="$WORK/actual.json"
ERR="$WORK/actual.err"
if ! java -jar "$CLI_JAR" app snapshot --workspace "$APP" --json > "$OUT" 2> "$ERR"; then
  log "FAIL: app snapshot exited non-zero"
  cat "$ERR" >&2
  exit 1
fi
# Treat JVM exceptions on stderr as failure, even after exit 0.
if grep -qiE "Exception|NoClassDefFound|ServiceConfigurationError|Caused by:" "$ERR"; then
  log "FAIL: JVM exception during inspection"
  cat "$ERR" >&2
  exit 1
fi
if ! grep -q '"declarations"' "$OUT"; then
  log "FAIL: no contract in output"
  cat "$OUT" >&2
  exit 1
fi
log "OK: assembled cli ran the full TASTy inspection"
