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
SCALA_CLI_OPTIONS=("$BLOOP_OPT" --suppress-outdated-dependency-warning --suppress-experimental-feature-warning)

SCRATCH="$(mktemp -d)"
STAGE="$(cd "$(mktemp -d)" && pwd -P)"
trap 'rm -rf "$STAGE" "$SCRATCH"' EXIT
BUILD_LOG="$OUT_ABS/build.log"
STEP_OUTPUT="$SCRATCH/step-output"
JAR="$SCRATCH/app.jar"
SHOWN_LINES=200
: > "$BUILD_LOG"

warn() { echo "WARNING: $*" >&2; }

run_step() {
  local status=0 log_lines
  STEP_TITLE="$1"
  shift
  [ ! -t 2 ] || echo "$STEP_TITLE..." >&2
  echo "== $STEP_TITLE" >> "$BUILD_LOG"
  log_lines="$(wc -l < "$BUILD_LOG")"
  "$@" >> "$BUILD_LOG" 2>&1 || status=$?
  LC_ALL=C sed -e $'s/\x1b\\[[0-9;]*[A-Za-z]//g' -e "s|$STAGE/||g" "$BUILD_LOG" > "$SCRATCH/clean-log"
  cat "$SCRATCH/clean-log" > "$BUILD_LOG"
  tail -n "+$((log_lines + 1))" "$BUILD_LOG" > "$STEP_OUTPUT"
  echo "== $STEP_TITLE (exit $status)" >> "$BUILD_LOG"
  return "$status"
}

# Only routine lines: any other one may be the only sign of a failure.
cat > "$SCRATCH/noise" <<'EOF'
^Publish gate: passed\.$
^Translations: up to date\.$
^  \+ .* [0-9.]+s$
^[A-Za-z0-9_.]+Spec:$
^\[storage\] (readAll|append|replaceAfter) path=
^\[marcel\] boot-timing:
^\[marcel\] boot: (reading event store at |effective visibility:$|WARNING (this app has authenticated commands|no active user holds the builder's roles))
^  [A-Za-z0-9]+ +: \(*(public|authenticated|hidden|sameUser\(|opaque access rule|UNSAFE OPAQUE)
^\[marcel\] promote: the boot state is canonical
^\[marcel\] (temporal rules|app\.crons|tracked effects) reconciled
^\[marcel\] (invoke|invokeByName|invokeQuery|invokeWebhook|cmd\.invoked|cmd\.dedup) (name|handler)=
^\[marcel\] (appendBatch|appendInternalBatchWhen) .*causation=
^\[marcel\] event type=[A-Za-z]+(Created|Updated|Deleted|Invoked|Requested|Materialized|Attempted|Renewed|Succeeded|Produced|Granted|Revoked) [a-z]
^\[marcel\] effect\.call .* outcome=ok$
^\[marcel\] query db\.
^Picked up _?JAVA_
^SLF4J
^WARNING: .*(sun\.misc\.Unsafe|LazyVals|java\.lang\.System|native access|native-access)
^ *(Downloading|Downloaded|Failed to download) [a-z]+://
^ *(Compiling|Compiled|Error compiling) project \(
^ *Warning: more than one project\.scala file
^ *(Cross-building is disabled|Cross builds are only|Defaulting to Scala|Scala [0-9.]+, (JS|JVM)$)
^\[(info|success)\]
EOF

show_output() {
  local shown="$SCRATCH/shown" count
  LC_ALL=C grep -avE -f "$SCRATCH/noise" "$STEP_OUTPUT" > "$shown" || true
  count="$(wc -l < "$shown")"
  head -n "$SHOWN_LINES" "$shown" >&2
  [ "$count" -le "$SHOWN_LINES" ] || echo "($((count - SHOWN_LINES)) more lines in $BUILD_LOG)" >&2
}
show_failure() { echo "FAILED: $STEP_TITLE" >&2; show_output; }

stop_build() {
  cat "$STAGE"/.scala-build/stacktraces/* >> "$BUILD_LOG" 2>/dev/null || true
  echo "The build failed. The full output is in $BUILD_LOG" >&2
  exit 1
}
stop_at_step() { show_failure; stop_build; }
require_step() { run_step "$@" || stop_at_step; }

# A failed check lets the others run, so that one build reports them all.
FAILED_CHECKS=0
report_failed_check() { show_failure; FAILED_CHECKS=$((FAILED_CHECKS + 1)); }
check_step() { run_step "$@" || { report_failed_check; return 1; }; }

count_tests() { LC_ALL=C grep -acE "$1" "$STEP_OUTPUT" || true; }
summarize_tests() {
  local summary skipped
  summary="$(count_tests '^  \+ ') passed"
  skipped="$(count_tests '^==> [is] ')"
  [ "$skipped" -eq 0 ] || summary+=", $skipped ignored or skipped"
  echo "$summary"
}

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

rm -rf "$STAGE/.scala-build/stacktraces"
# Remove a copied link; otherwise ln -s follows its stale target.
rm -rf "$STAGE/.framework-sources"
ln -s "$REPO/framework" "$STAGE/.framework-sources"

bash framework/scripts/framework-version.sh render "$VERSION_KIND" "$STAGE"
export MARCEL_CONTRACT_SCHEMA="$REPO/framework/contract/app-contract.schema.json"
export MARCEL_BLOOP_HEAP="${MARCEL_BUILD_HEAP:-4g}"
cd "$STAGE"

# Exit code 2 is a finding, not code that does not compile: tests still run.
VERIFY_STATUS=0
run_step "check the app against its contract" "$REPO/marcel" app verify || VERIFY_STATUS=$?
case "$VERIFY_STATUS" in
  0) show_output ;;
  2) report_failed_check ;;
  *) stop_at_step ;;
esac

require_step "package the server" scala-cli package project.scala shared jvm "${SCALA_CLI_OPTIONS[@]}" \
  --platform jvm --main-class marcel.server.AppRunner --assembly --preamble=false -o "$JAR" -f \
  --suppress-directives-in-multiple-files-warning

if check_step "run the server tests" \
  env MARCEL_LOCALE=en scala-cli test . "${SCALA_CLI_OPTIONS[@]}" --platform jvm; then
  SERVER_TESTS="$(summarize_tests)"
fi

if [ -z "$(find test-js -name '*.scala' ! -name project.scala 2>/dev/null)" ]; then
  PAGE_TESTS="none in the app"
elif ! command -v node >/dev/null; then
  PAGE_TESTS="did not run"
  warn "the page tests in test-js/ did not run, because they need Node and it is not installed"
# Pages that draw UI components need this script in Node first.
elif check_step "run the page tests" \
  env NODE_OPTIONS="${NODE_OPTIONS:-} --require=\"$REPO/framework/jvm/resources/marcel-ui/runtime.js\"" \
  scala-cli test . "${SCALA_CLI_OPTIONS[@]}" --platform scala-js; then
  PAGE_TESTS="$(summarize_tests)"
fi

if check_step "check the translations" "$REPO/marcel" i18n check --jar "$JAR"; then
  show_output
fi

[ "$FAILED_CHECKS" -eq 0 ] || stop_build

require_step "build the CSS" bash "$REPO/infra/tailwind.sh" -i app.css.src -o web/app.css -c tailwind.config.js

# After the CSS, because it also writes the Brotli copies.
require_step "build the page's JavaScript" env MARCEL_CLI_HEAP="${MARCEL_CLI_HEAP:-2g}" "$REPO/marcel" app bundle

VIEWS_STATUS=0
run_step "build the views for the server" bash "$REPO/infra/package-views.sh" "$STAGE" "$JAR" || VIEWS_STATUS=$?
case "$VIEWS_STATUS" in
  0) ;;
  3) warn "the app's views do not compile for the server, so browsers draw every page" \
       "and static pages stop the build"
     show_output ;;
  *) warn "adding the views failed (exit $VIEWS_STATUS), which is not the app's fault;" \
       "browsers draw every page and static pages stop the build"
     show_output ;;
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
echo "Built $OUT_ABS: the contract and the translations match." \
  "Server tests: $SERVER_TESTS. Page tests: $PAGE_TESTS."
