#!/usr/bin/env bash
set -euo pipefail

FRAMEWORK_JVM_JAR="${1:?framework jvm jar path required}"
OUT="${2:?output jar path required}"
CLI_DIR="$(cd "$(dirname "$0")" && pwd)"

DEST="$CLI_DIR/.lib/marcel-framework-jvm.jar"
mkdir -p "$CLI_DIR/.lib"
[ "$FRAMEWORK_JVM_JAR" -ef "$DEST" ] || cp -f "$FRAMEWORK_JVM_JAR" "$DEST"

SBT_OPTS="${SBT_OPTS:--Xmx4g}" "$CLI_DIR/../scripts/sbt.sh" marcelCli/assembly
cp -f "$CLI_DIR/../target/marcel-cli.jar" "$OUT"
