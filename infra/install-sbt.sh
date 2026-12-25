#!/usr/bin/env bash
set -euo pipefail
ROOT="${1:?repository root required}"

command -v sbt >/dev/null && exit 0
SBT_VERSION="$(sed -n 's/^sbt.version=//p' "$ROOT/project/build.properties")"
[ -n "$SBT_VERSION" ] || { echo "install-sbt: no sbt.version in $ROOT/project/build.properties" >&2; exit 1; }
DOWNLOAD="$(mktemp -d)"
trap 'rm -rf "$DOWNLOAD"' EXIT
curl -fL --retry 3 --retry-all-errors "https://github.com/sbt/sbt/releases/download/v${SBT_VERSION}/sbt-${SBT_VERSION}.zip" \
  -o "$DOWNLOAD/sbt.zip"
unzip -qo "$DOWNLOAD/sbt.zip" -d /opt
ln -sf /opt/sbt/bin/sbt /usr/local/bin/sbt
