#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
die() { echo "marcel dev: $*" >&2; exit 1; }

WORKSPACE="."
ARGUMENTS=("$@")
while [ "$#" -gt 0 ]; do
  if [ "$1" = --workspace ] && [ "$#" -ge 2 ]; then WORKSPACE="$2"; fi
  shift
done

# A wrong path or option is the command's to report.
if [ "${ARGUMENTS[0]:-}" != status ] && [ -f "$WORKSPACE/project.scala" ]; then
  WORKSPACE="$(cd "$WORKSPACE" && pwd)"
  # `marcel dev status` waits for this process, which becomes the command.
  mkdir -p "$WORKSPACE/data/dev"
  STARTING="$WORKSPACE/data/dev/starting-pid"
  trap 'rm -f "$STARTING"' EXIT
  echo "$$" > "$STARTING"
  command -v curl >/dev/null || die "curl is not installed"
  bash "$ROOT/infra/app-sdk/check-java.sh"
  scala-cli version --offline >/dev/null || die "scala-cli does not run"
  source "$ROOT/framework/scripts/use-framework-repository.sh"
  VERSION_KIND="$(framework_version_kind)" || die "bad framework version kind"
  # Older jars of the same release version would run unnoticed.
  [ "$VERSION_KIND" = --dev ] || [ -n "${MARCEL_FRAMEWORK_REPOSITORY:-}" ] \
    || die "a release framework needs its folder in MARCEL_FRAMEWORK_REPOSITORY"
  use_framework_repository "$VERSION_KIND" "" || die "no framework repository"
fi

export MARCEL_SDK_ROOT="$ROOT"
# Linking the page needs memory for the whole library graph.
: "${MARCEL_CLI_HEAP:=1g}"
export MARCEL_CLI_HEAP
exec bash "$ROOT/marcel" app dev ${ARGUMENTS[@]+"${ARGUMENTS[@]}"}
