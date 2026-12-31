#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."  # repo root
REPO="$(pwd)"

die() { echo "build-app: $*" >&2; exit 1; }
WS="${1:-}"
OUT="${2:-}"
[ -n "$WS" ] && [ -n "$OUT" ] || die "usage: build-app.sh <workspace-dir> <outdir>"
[ -d "$WS" ] || die "no workspace at $WS"
if [[ ! -f "$WS/.studio/app-contract.json" && ! -f "$WS/.studio/use-cases.json" ]]; then
  die "$WS is missing .studio/app-contract.json"
fi

mkdir -p "$OUT"
OUT_ABS="$(cd "$OUT" && pwd)"
BLOOP_OPT="--bloop-java-opt=-Xmx${MARCEL_BUILD_HEAP:-4g}"
# With -q, scala-cli prints only what stops it.
SCALA_CLI_OPTIONS=("$BLOOP_OPT" -q --suppress-outdated-dependency-warning --suppress-experimental-feature-warning)

SCRATCH="$(mktemp -d)"
STAGE="$(cd "$(mktemp -d)" && pwd -P)"
trap 'rm -rf "$STAGE" "$SCRATCH"' EXIT
BUILD_LOG="$OUT_ABS/build.log"
STEP_OUTPUT="$SCRATCH/step-output"
JAR="$SCRATCH/app.jar"
SHOWN_LINES=200
: > "$BUILD_LOG"

warn() { echo "WARNING: $*" >&2; }

# Runs a step and keeps its output for the log and for show_* below.
run_step() {
  local title="$1" status=0
  shift
  [ ! -t 2 ] || echo "$title..." >&2
  "$@" > "$STEP_OUTPUT.raw" 2>&1 || status=$?
  sed -e $'s/\x1b\\[[0-9;]*[A-Za-z]//g' -e "s|$STAGE/||g" "$STEP_OUTPUT.raw" > "$STEP_OUTPUT"
  { echo "== $title (exit $status)"; cat "$STEP_OUTPUT"; } >> "$BUILD_LOG"
  return "$status"
}

show_first_lines() {
  local lines="$1" count
  count="$(wc -l < "$lines")"
  head -n "$SHOWN_LINES" "$lines" >&2
  [ "$count" -le "$SHOWN_LINES" ] || echo "($((count - SHOWN_LINES)) more lines in $BUILD_LOG)" >&2
}

show_failure() {
  local title="$1" shown="$SCRATCH/shown"
  # A failed test starts with "==> X" and ends where the next output starts.
  awk '/^  \+ |^==> |^\[(marcel|storage)\]|^[a-z][A-Za-z0-9_.]*\.[A-Z][A-Za-z0-9_]*:$|^Error: / { shows = 0 }
    /^==> X / { shows = 1 }
    shows' "$STEP_OUTPUT" > "$shown"
  [ -s "$shown" ] \
    || grep -vE '^(WARNING: .*(sun\.misc\.Unsafe|LazyVals)|SLF4J|Picked up )' "$STEP_OUTPUT" \
    | tail -n "$SHOWN_LINES" > "$shown" || true
  echo "FAILED: $title" >&2
  show_first_lines "$shown"
}

stop_build() {
  echo "The build failed. The full output is in $BUILD_LOG" >&2
  exit 1
}
stop_at() { show_failure "$1"; stop_build; }

# The build cannot go on without this step.
require_step() { run_step "$@" || stop_at "$1"; }

# A failed check lets the others run, so that one build reports them all.
FAILED_CHECKS=0
report_failed_check() { show_failure "$1"; FAILED_CHECKS=$((FAILED_CHECKS + 1)); }
check_step() { run_step "$@" || { report_failed_check "$1"; return 1; }; }

show_report_warnings() {
  awk '/^[^ ]|^  \[/ { shows = 0 } /^  \[warning\]/ { shows = 1 } shows' "$STEP_OUTPUT" >&2
}

count_passed_tests() { grep -c '^  + ' "$STEP_OUTPUT" || true; }

source framework/scripts/use-framework-repository.sh
VERSION_KIND="$(framework_version_kind)" || die "bad framework version kind"
require_step "find the framework" use_framework_repository "$VERSION_KIND" "$SCRATCH"

SKEL="framework/.skeleton"
[ -f "$SKEL/.scalafmt.conf" ] && cp "$SKEL/.scalafmt.conf" "$STAGE/.scalafmt.conf"
# `data/` holds the app's local database, uploads and secret.
(
  shopt -s dotglob
  for entry in "$WS"/*; do
    [ "${entry##*/}" = data ] || cp -R "$entry" "$STAGE/"
  done
)
rm -f "$STAGE/tailwind.config.js"
cp "$SKEL/tailwind.config.js" "$STAGE/tailwind.config.js"

# Remove a copied link; otherwise ln -s follows its stale target.
rm -rf "$STAGE/.framework-sources"
ln -s "$REPO/framework" "$STAGE/.framework-sources"

bash framework/scripts/framework-version.sh render "$VERSION_KIND" "$STAGE"
export MARCEL_CONTRACT_SCHEMA="$REPO/framework/contract/app-contract.schema.json"
export MARCEL_BLOOP_HEAP="${MARCEL_BUILD_HEAP:-4g}"
cd "$STAGE"

# Exit code 2 is a finding about an app that compiles, so the tests still run.
VERIFY_STATUS=0
run_step "check the app against its contract" "$REPO/marcel" app verify || VERIFY_STATUS=$?
case "$VERIFY_STATUS" in
  0) show_report_warnings ;;
  2) report_failed_check "check the app against its contract" ;;
  *) stop_at "check the app against its contract" ;;
esac

require_step "package the server" scala-cli package project.scala shared jvm "${SCALA_CLI_OPTIONS[@]}" \
  --platform jvm --main-class marcel.server.AppRunner --assembly --preamble=false -o "$JAR" -f \
  --suppress-directives-in-multiple-files-warning

PASSED_TESTS=""
if check_step "run the server tests" \
  env MARCEL_LOCALE=en scala-cli test . "${SCALA_CLI_OPTIONS[@]}" --platform jvm; then
  PASSED_TESTS="$(count_passed_tests) server test(s)"
fi

if [ -z "$(find test-js -name '*.scala' ! -name project.scala 2>/dev/null)" ]; then
  PASSED_TESTS+=" and no page tests"
elif ! command -v node >/dev/null; then
  PASSED_TESTS+=" and no page tests"
  warn "the page tests in test-js/ did not run, because they need Node and it is not installed"
# Pages that draw UI components need this script in Node first.
elif check_step "run the page tests" \
  env NODE_OPTIONS="${NODE_OPTIONS:-} --require=\"$REPO/framework/jvm/resources/marcel-ui/runtime.js\"" \
  scala-cli test . "${SCALA_CLI_OPTIONS[@]}" --platform scala-js; then
  PASSED_TESTS+=" and $(count_passed_tests) page test(s)"
fi

# The copy manifest lives inside the jar.
if check_step "check the translations" "$REPO/marcel" i18n check --jar "$JAR"; then
  show_report_warnings
fi

[ "$FAILED_CHECKS" -eq 0 ] || stop_build

require_step "build the CSS" bash "$REPO/infra/tailwind.sh" -i app.css.src -o web/app.css -c tailwind.config.js

# After the CSS, because it also writes the Brotli copies.
require_step "build the page's JavaScript" env MARCEL_CLI_HEAP="${MARCEL_CLI_HEAP:-2g}" "$REPO/marcel" app bundle

VIEWS_STATUS=0
run_step "build the views for the server" bash "$REPO/infra/package-views.sh" "$STAGE" "$JAR" || VIEWS_STATUS=$?
case "$VIEWS_STATUS" in
  0) ;;
  3) show_failure "build the views for the server"
     warn "the app's views do not compile for the server, so browsers draw every page" \
       "and static pages stop the build" ;;
  *) show_failure "build the views for the server"
     warn "adding the views failed (exit $VIEWS_STATUS), which is not the app's fault;" \
       "browsers draw every page and static pages stop the build" ;;
esac

mkdir -p web/assets
cp "$REPO/framework/shared/resources/META-INF/marcel-framework/THIRD-PARTY-LIBRARIES.txt" \
  web/assets/third-party-libraries.txt

# Prepare the stage copy only; the workspace's index.html is user source.
require_step "prepare the served index" \
  java -cp "$JAR" marcel.runtime.publication.PublishedIndexPreparer "$STAGE/web"
require_step "print the app schema" java -cp "$JAR" marcel.server.AppSchemaPrinter "$OUT_ABS/schema.json"

cp "$JAR" "$OUT_ABS/app.jar"
cp web/app.js web/app.css "$OUT_ABS/"
rm -rf "$OUT_ABS/web"
cp -R web "$OUT_ABS/web"
# The image runs as another user, whatever this machine's umask is.
chmod -R a+rX "$OUT_ABS/web" "$OUT_ABS/app.jar"
echo "Built $OUT_ABS: the contract and the translations match, and $PASSED_TESTS passed."
