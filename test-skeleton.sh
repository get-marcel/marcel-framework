#!/usr/bin/env bash
# Build the skeleton the way an app build does: render the project, then compile,
# bundle, test and package it.
#
#   ./test-skeleton.sh         # run, then delete the throwaway workdir
#   KEEP=1 ./test-skeleton.sh  # keep the workdir (path printed) for debugging
set -uo pipefail
cd "$(dirname "$0")"
REPO="$PWD"

WORK="$(mktemp -d -t marcel-skeleton-XXXXXX)"
cleanup() {
  if [ "${KEEP:-0}" = "1" ]; then
    echo "[skeleton-check] kept workdir: $WORK"
  else
    rm -rf "$WORK"
  fi
}
trap cleanup EXIT

source framework/scripts/use-framework-repository.sh
VERSION_KIND="$(framework_version_kind)" || exit 1
use_framework_repository "$VERSION_KIND" "$WORK" || exit 1

APP="$WORK/app"
cp -R framework/.skeleton "$APP"
bash framework/scripts/framework-version.sh render "$VERSION_KIND" "$APP" || exit 1

BLOOP_HEAP="--bloop-java-opt=-Xmx${MARCEL_BLOOP_HEAP:-4g}"
WARNING_POLICY=(--scalac-option "-Wconf:any:error")
failed=0
step() {
  local title="$1"
  shift
  echo "===== $title ====="
  if (cd "$APP" && "$@"); then
    echo "  $title: PASS"
  else
    echo "  $title: FAIL"
    failed=1
  fi
}

step "compile jvm" scala-cli --power compile "$BLOOP_HEAP" "${WARNING_POLICY[@]}" project.scala shared jvm --platform jvm
step "bundle js" scala-cli --power package "$BLOOP_HEAP" "${WARNING_POLICY[@]}" project.scala shared js \
  --platform scala-js -o web/app.js -f --js-mode release
step "test jvm" scala-cli --power test "$BLOOP_HEAP" "${WARNING_POLICY[@]}" . --platform jvm
step "package jar" scala-cli --power package "$BLOOP_HEAP" "${WARNING_POLICY[@]}" project.scala shared jvm \
  --platform jvm --main-class marcel.server.AppRunner --assembly --preamble=false -o "$APP/app.jar" -f \
  --suppress-directives-in-multiple-files-warning

expected="$(bash "$REPO/framework/scripts/framework-version.sh" print "$VERSION_KIND")"
embedded="$(unzip -p "$APP/app.jar" marcel/framework-version.txt 2>/dev/null || true)"
if [ -n "$expected" ] && [ "$embedded" = "$expected" ]; then
  echo "  jar carries framework version $expected: PASS"
else
  echo "  jar carries framework version: FAIL (expected '$expected', found '$embedded')"
  failed=1
fi

if [ "$failed" = "0" ]; then
  echo "skeleton OK"
else
  echo "skeleton has failures (see above)"
  exit 1
fi
