#!/usr/bin/env bash
# Publish the jar before its dev version for concurrent builds.
set -euo pipefail

REPO="$(cd "$(dirname "$0")/.." && pwd)"
LIB="$REPO/marcel-cli/.lib"
JAR="$LIB/marcel-framework-jvm.jar"
FP_FILE="$LIB/.framework-fp"
VERSION_TOOL="$REPO/framework/scripts/framework-version.sh"

CUR="$(bash "$VERSION_TOOL" print --dev)"
if [ -f "$JAR" ] && [ -f "$FP_FILE" ] && [ "$(cat "$FP_FILE" 2>/dev/null)" = "$CUR" ]; then
  exit 0
fi

mkdir -p "$LIB"
TMP="$JAR.tmp-$$"
trap 'rm -f "$TMP"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
echo "[ensure-framework-jar] building $JAR (framework source changed)" >&2
bash "$VERSION_TOOL" package jvm --dev "$TMP"
mv -f "$TMP" "$JAR"
echo "$CUR" > "$FP_FILE"
