#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
USAGE="usage: marcel build [--workspace PATH] [--image TAG]"
die() { echo "marcel build: $*" >&2; exit 1; }

WORKSPACE="."
IMAGE=""
while [ "$#" -gt 0 ]; do
  [ "$#" -ge 2 ] && [ -n "$2" ] || die "$USAGE"
  case "$1" in
    --workspace) WORKSPACE="$2" ;;
    --image) IMAGE="$2" ;;
    *) die "$USAGE" ;;
  esac
  shift 2
done

WORKSPACE="$(cd "$WORKSPACE" && pwd)"

TOOLS=(java scala-cli curl unzip)
[ -z "$IMAGE" ] || TOOLS+=(docker)
for tool in "${TOOLS[@]}"; do
  command -v "$tool" >/dev/null || die "$tool is not installed"
done
JAVA_SETTINGS="$(java -XshowSettings:properties -version 2>&1)" \
  || die "java does not run: $JAVA_SETTINGS"
JAVA_VERSION="$(sed -n 's/^ *java\.specification\.version = //p' <<<"$JAVA_SETTINGS")"
[ "${JAVA_VERSION%%.*}" -ge 25 ] || die "needs Java 25 or newer; java is $JAVA_VERSION"

DIST="$WORKSPACE/dist"
bash "$ROOT/infra/build-app.sh" "$WORKSPACE" "$DIST"
cp "$ROOT/infra/app-image/Dockerfile" "$DIST/Dockerfile"
[ -z "$IMAGE" ] || docker build -t "$IMAGE" "$DIST"
