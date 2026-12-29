#!/usr/bin/env bash
set -euo pipefail

repository_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture_root="$(mktemp -d)"
trap 'rm -rf "$fixture_root"' EXIT

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  cat "$fixture_root/output" "$fixture_root/errors" >&2
  exit 1
}

sdk="$fixture_root/sdk with space"
mkdir -p "$fixture_root/bin" "$sdk/marcel-cli" "$sdk/infra/app-sdk"
cp "$repository_root/marcel" "$sdk/"
cp -R "$repository_root/marcel-cli/help" "$sdk/marcel-cli/"
echo 'echo "ran new $*"' > "$sdk/infra/app-sdk/new-app.sh"
for tool in java sbt scala-cli; do
  printf '#!/usr/bin/env bash\necho "ran %s $*"\n' "$tool" > "$fixture_root/bin/$tool"
done
chmod +x "$fixture_root/bin/"*
touch "$fixture_root/marcel-cli.jar"
export PATH="$fixture_root/bin:$PATH" MARCEL_CLI_JAR="$fixture_root/marcel-cli.jar"

marcel() { "$sdk/marcel" "$@" > "$fixture_root/output" 2> "$fixture_root/errors"; }

expect_help() {
  local topic="$1"
  shift
  marcel "$@" || fail "marcel $*: failed"
  cmp -s "$fixture_root/output" "$sdk/marcel-cli/help/$topic.txt" \
    || fail "marcel $*: did not print $topic.txt"
  [ ! -s "$fixture_root/errors" ] || fail "marcel $*: wrote to standard error"
}

expect_run() {
  local expected="$1"
  shift
  marcel "$@" || fail "marcel $*: failed"
  grep -qF -- "$expected" "$fixture_root/output" || fail "marcel $*: did not run '$expected'"
}

expect_help marcel
for arguments in help --help -h "help help" "help --help"; do
  # shellcheck disable=SC2086
  expect_help marcel $arguments
done

listed="$(sed -n 's/^  \([a-z][a-z0-9-]*\)  .*/\1/p; s/^Coding agents also use: //p' \
  "$sdk/marcel-cli/help/marcel.txt" | tr -d ,)"
for command in $listed; do
  marcel help "$command" || fail "marcel help $command: failed"
  grep -q "marcel $command" "$fixture_root/output" || fail "marcel help $command: not about it"
done
dispatched="$(sed -n 's/^    \([a-z][a-z0-9-]*\)) shift; exec .*/\1/p' "$sdk/marcel")"
[ -n "$dispatched" ] || fail "found no command in the marcel script"
for command in $dispatched; do
  grep -qw -- "$command" <<<"$listed" || fail "$command is not in the list"
done
for file in "$sdk/marcel-cli/help/"*.txt; do
  topic="$(basename "$file" .txt)"
  [ "$topic" = marcel ] || grep -qw -- "$topic" <<<"$listed" || fail "$topic is not in the list"
done

expect_help new new --help
expect_help deploy deploy --name my-app -h
expect_help app app verify --help
expect_help app help app verify
expect_help dev dev status --help
expect_help login whoami --help
for group in app contract i18n token; do expect_help "$group" "$group"; done

expect_run "ran new my-app" new my-app
expect_run "ran scala-cli --help" scala-cli --help
expect_run "app verify" app verify
expect_run "nonsense" nonsense

for topic in nonsense ../help/new; do
  status=0
  marcel help "$topic" || status=$?
  [ "$status" -eq 4 ] || fail "marcel help $topic: exited with $status"
  grep -qF "Unknown command: marcel $topic" "$fixture_root/errors" || fail "marcel help $topic"
  [ "$(wc -l < "$fixture_root/errors")" -eq 2 ] || fail "marcel help $topic: not two lines"
done
