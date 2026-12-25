#!/usr/bin/env bash
# Usage: build-framework-jars.sh --release|--dev [out-dir]
set -euo pipefail
cd "$(dirname "$0")/.."   # repo root

VERSION_KIND="${1:-}"
case "$VERSION_KIND" in
  --release|--dev) ;;
  *) echo "usage: build-framework-jars.sh --release|--dev [out-dir]" >&2; exit 2 ;;
esac
OUT="${2:-artifacts}"
mkdir -p "$OUT"
OUT_ABS="$(cd "$OUT" && pwd)"

log() { echo "[build-framework-jars] $*"; }

log "marcel-framework-jvm.jar (library)"
bash framework/scripts/framework-version.sh package jvm "$VERSION_KIND" "$OUT_ABS/marcel-framework-jvm.jar"

log "marcel-framework-js.jar (library)"
bash framework/scripts/framework-version.sh package js "$VERSION_KIND" "$OUT_ABS/marcel-framework-js.jar"
