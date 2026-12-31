#!/usr/bin/env bash
set -euo pipefail

repository_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture_root="$(mktemp -d)"
trap 'rm -rf "$fixture_root"' EXIT
output="$fixture_root/output"

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  cat "$output" >&2
  exit 1
}

sdk="$fixture_root/sdk with space"
stubs="$fixture_root/bin"
mkdir -p "$stubs" "$sdk/infra" "$sdk/framework/scripts" "$sdk/framework/.skeleton" \
  "$sdk/framework/shared/resources/META-INF/marcel-framework"
cp "$repository_root/infra/build-app.sh" "$sdk/infra/"
touch "$sdk/framework/.skeleton/tailwind.config.js" \
  "$sdk/framework/shared/resources/META-INF/marcel-framework/THIRD-PARTY-LIBRARIES.txt"
cat > "$sdk/framework/scripts/use-framework-repository.sh" <<'EOS'
framework_version_kind() { echo --release; }
use_framework_repository() { export HAS_FRAMEWORK_REPOSITORY=1; }
EOS
: > "$sdk/framework/scripts/framework-version.sh"
echo 'echo css > web/app.css' > "$sdk/infra/tailwind.sh"
echo 'echo "views log"; exit "${VIEWS_EXIT:-0}"' > "$sdk/infra/package-views.sh"

cat > "$sdk/marcel" <<'EOS'
#!/usr/bin/env bash
echo "Picked up JAVA_TOOL_OPTIONS: noise" >&2
case "$1 $2" in
  "app verify") echo "${VERIFY_REPORT:-Publish gate: passed.}"; exit "${VERIFY_EXIT:-0}" ;;
  "app bundle") echo js > web/app.js ;;
  "i18n check") echo "${I18N_REPORT:-Translations: up to date.}"; exit "${I18N_EXIT:-0}" ;;
esac
EOS
cat > "$stubs/scala-cli" <<'EOS'
#!/usr/bin/env bash
[ -n "${HAS_FRAMEWORK_REPOSITORY:-}" ] || { echo "no framework repository"; exit 1; }
arguments=" $* "
if [ "$1" = package ]; then
  [ -z "${PACKAGE_FAILS:-}" ] || { printf '[error] ./jvm/Main.scala:%s:1\n' {1..201}; exit 1; }
  while [ "$1" != -o ]; do shift; done
  echo jar > "$2"
  exit 0
fi
echo "Downloading https://noise"
echo "[marcel] boot-timing: noise of the app"
printf '[marcel] boot: effective visibility:\n  noise : (public OR sameUser(noiseId))\n'
echo "[marcel] event type=EntityCreated entity=noise ref=1"
[ -z "${KILLS_BUILD:-}" ] || { kill -9 "$PPID"; exit 1; }
printf '\033[32mapp.GoodSpec:\033[0m\n\033[32m  + \033[0madds 0.1s\n'
[ -z "${SKIPS_TESTS:-}" ] || printf '==> i app.GoodSpec.later ignored 0.0s\n==> s app.GoodSpec.other skipped 0.0s\n'
case "$arguments" in
  *scala-js*)
    [[ "$NODE_OPTIONS" = *'--require="'*'/sdk with space/framework/jvm/resources/marcel-ui/runtime.js"' ]] \
      || { echo "no UI runtime"; exit 1; }
    failure="${PAGE_TESTS_FAIL:-}" ;;
  *) failure="${SERVER_TESTS_FAIL:-}" ;;
esac
[ -n "$failure" ] || exit 0
printf '\033[91m==> X app.%s\033[0m 0.1s\n  at %s/test/Spec.scala:3\n' "$failure" "$PWD"
printf 'refused:\nError: row 3\n  + added line\n  + passes 0.1s\n[marcel] promote: the boot state is canonical, noise\n'
printf '[marcel] async hook failed job=Remind\n[marcel] event type=JobFailed job=1\n'
printf 'zero \0 byte\nbad \377 byte\nthe process died\n'
mkdir -p .scala-build/stacktraces
echo "trace of $failure" > .scala-build/stacktraces/1.log
exit 1
EOS
printf '#!/bin/sh\ntrue\n' > "$stubs/java"
printf '#!/bin/sh\ntrue\n' > "$stubs/node"
chmod +x "$sdk/marcel" "$stubs"/*

app="$fixture_root/app"
mkdir -p "$app/.studio" "$app/web" "$app/test-js"
touch "$app/.studio/app-contract.json" "$app/test-js/project.scala" "$app/test-js/PageSpec.scala"

build() { TMPDIR="$fixture_root" PATH="$stubs:$PATH" bash "$sdk/infra/build-app.sh" "$app" "$app/dist" > "$output" 2>&1; }
expect_line() { LC_ALL=C grep -aqxF -- "$2" "$output" || fail "$1: did not print '$2'"; }
expect_no_noise() { ! LC_ALL=C grep -aqE 'noise|^  \+ .* 0\.1s' "$output" || fail "$1: printed noise"; }

build || fail "no problem: failed"
[ "$(wc -l < "$output")" -eq 1 ] || fail "no problem: printed more than one line"
grep -qF "Server tests: 1 passed. Page tests: 1 passed." "$output" || fail "no problem: wrong summary"
[ -s "$app/dist/app.jar" ] && [ -s "$app/dist/web/app.js" ] || fail "no problem: files are missing"
grep -q "noise of the app" "$app/dist/build.log" || fail "no problem: the log is incomplete"

SKIPS_TESTS=1 build || fail "skipped tests: failed"
grep -qF "Server tests: 1 passed, 2 ignored or skipped." "$output" || fail "skipped tests: wrong summary"

! VERIFY_EXIT=2 VERIFY_REPORT="  [error] STALE" I18N_EXIT=2 I18N_REPORT="  [error] I18N_PENDING" \
  SERVER_TESTS_FAIL=ServerSpec PAGE_TESTS_FAIL=PageSpec build || fail "every check fails: passed"
for line in "  [error] STALE" "==> X app.ServerSpec 0.1s" "  at test/Spec.scala:3" \
  "refused:" "Error: row 3" "  + added line" "the process died" \
  "[marcel] async hook failed job=Remind" "[marcel] event type=JobFailed job=1" \
  $'bad \377 byte' \
  "==> X app.PageSpec 0.1s" "  [error] I18N_PENDING"; do
  expect_line "every check fails" "$line"
done
expect_no_noise "every check fails"
grep -q "trace of PageSpec" "$app/dist/build.log" || fail "every check fails: the log has no stack trace"

! KILLS_BUILD=1 build || fail "a killed build: passed"
grep -qxF "== run the server tests" "$app/dist/build.log" || fail "a killed build: the log has no step"
[ "$(tail -n 1 "$app/dist/build.log")" = "[marcel] event type=EntityCreated entity=noise ref=1" ] \
  || fail "a killed build: the log has no output of the step"

! VERIFY_EXIT=3 VERIFY_REPORT="does not compile" SERVER_TESTS_FAIL=ServerSpec build \
  || fail "code that does not compile: passed"
expect_line "code that does not compile" "does not compile"
! grep -q ServerSpec "$output" || fail "code that does not compile: ran the tests"

! PACKAGE_FAILS=1 build || fail "a failed step: passed"
expect_line "a failed step" "[error] ./jvm/Main.scala:1:1"
expect_line "a failed step" "(1 more lines in $app/dist/build.log)"

VERIFY_REPORT=$'Publish gate: passed. 1 warning.\n  [warning] PAGE_UNTESTED\n      hint: test it' build \
  || fail "a warning: failed"
expect_line "a warning" "  [warning] PAGE_UNTESTED"
expect_line "a warning" "      hint: test it"
expect_no_noise "a warning"

VIEWS_EXIT=3 build || fail "views that do not compile: failed"
expect_line "views that do not compile" "views log"
grep -q "browsers draw every page" "$output" || fail "views that do not compile: no warning"
! grep -q FAILED "$output" || fail "views that do not compile: reported a failure"

mv "$app/test-js/PageSpec.scala" "$fixture_root/"
build || fail "no page tests: failed"
grep -qF "Server tests: 1 passed. Page tests: none in the app." "$output" || fail "no page tests: wrong summary"
mv "$fixture_root/PageSpec.scala" "$app/test-js/"

# Each folder on PATH that has Node gives way to a copy without it.
rm "$stubs/node"
while node_directory="$(dirname "$(type -P node)")" && [ "$node_directory" != . ]; do
  without_node="$(mktemp -d "$fixture_root/without-node.XXXXXX")"
  ln -s "$node_directory"/* "$without_node/"
  rm "$without_node/node"
  PATH=":$PATH:"
  PATH="${PATH//":$node_directory:"/":$without_node:"}"
  PATH="${PATH#:}"
  PATH="${PATH%:}"
  hash -r
done
PAGE_TESTS_FAIL=PageSpec build || fail "no Node: failed"
grep -q "WARNING: the page tests in test-js/ did not run" "$output" || fail "no Node: no warning"
grep -qF "Server tests: 1 passed. Page tests: did not run." "$output" || fail "no Node: wrong summary"
