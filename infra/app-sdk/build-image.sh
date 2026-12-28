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

TOOLS=(curl)
[ -z "$IMAGE" ] || TOOLS+=(docker)
for tool in "${TOOLS[@]}"; do
  command -v "$tool" >/dev/null || die "$tool is not installed"
done
bash "$ROOT/infra/app-sdk/check-java.sh"
scala-cli version --offline >/dev/null || die "scala-cli does not run"

# build-app.sh renders only its copy; the other commands read these files.
if [ -d "$WORKSPACE/.studio" ]; then
  source "$ROOT/framework/scripts/use-framework-repository.sh"
  VERSION_KIND="$(framework_version_kind)"
  bash "$ROOT/framework/scripts/framework-version.sh" render "$VERSION_KIND" "$WORKSPACE"
fi

DIST="$WORKSPACE/dist"
bash "$ROOT/infra/build-app.sh" "$WORKSPACE" "$DIST"
cp "$ROOT/infra/app-image/Dockerfile" "$DIST/Dockerfile"
[ -n "$IMAGE" ] || exit 0
docker build -t "$IMAGE" "$DIST"
# Docker hides the Dockerfile's own warning when it builds in a terminal.
docker run --rm --pull never --entrypoint test "$IMAGE" -s /opt/marcel/startup.aot.gz \
  || echo "WARNING: $IMAGE has no startup cache, so it will start slower" >&2
