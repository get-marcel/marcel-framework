#!/usr/bin/env bash
set -euo pipefail

repository_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture_root="$(mktemp -d)"
trap 'rm -rf "$fixture_root"' EXIT

mkdir "$fixture_root/bin"
cat > "$fixture_root/bin/sbt" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" > "$SBT_STUB_ARGUMENTS"
EOF
chmod +x "$fixture_root/bin/sbt"
export PATH="$fixture_root/bin:$PATH"
export SBT_STUB_ARGUMENTS="$fixture_root/arguments"

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  exit 1
}

expect_sbt_arguments() {
  local description="$1" batch="$2"
  shift 2
  local expected=()
  while [ "$1" != "--" ]; do
    expected+=("$1")
    shift
  done
  shift
  rm -f "$SBT_STUB_ARGUMENTS"
  MARCEL_SBT_BATCH="$batch" bash "$repository_root/scripts/sbt.sh" "$@" \
    || fail "$description: scripts/sbt.sh exited $?"
  printf '%s\n' "${expected[@]}" > "$fixture_root/expected"
  cmp -s "$fixture_root/expected" "$SBT_STUB_ARGUMENTS" \
    || fail "$description: sbt got $(tr '\n' ' ' < "$SBT_STUB_ARGUMENTS")"
}

expect_rejected() {
  local description="$1"
  shift
  rm -f "$SBT_STUB_ARGUMENTS"
  local status=0
  bash "$repository_root/scripts/sbt.sh" "$@" 2> "$fixture_root/errors" || status="$?"
  [ "$status" -eq 2 ] || fail "$description: exited $status, expected 2"
  [ ! -e "$SBT_STUB_ARGUMENTS" ] || fail "$description: sbt was started"
  grep -q '^usage: scripts/sbt.sh' "$fixture_root/errors" || fail "$description: no usage"
}

expect_sbt_arguments "client run joins commands" "" \
  --client "supervision/compile; supervision/testOnly marcel.test.FooSpec" \
  -- supervision/compile "supervision/testOnly marcel.test.FooSpec"
expect_sbt_arguments "batch run starts a fresh server" 1 \
  --server --batch "marcelCli/test" -- marcelCli/test
expect_sbt_arguments "shutdown never batches" 1 --client shutdown -- shutdown
expect_sbt_arguments "a task after a test run is its own command" "" \
  --client "frameworkJVM/test; frameworkJS/test" -- frameworkJVM/test frameworkJS/test
expect_sbt_arguments "a scoped task with arguments after a test run" "" \
  --client "test; coverageReport/run coverage-data" -- test "coverageReport/run coverage-data"
expect_rejected "an empty call"
expect_rejected "an unquoted testOnly filter" supervision/testOnly marcel.test.FooSpec
expect_rejected "an unquoted test glob" test '*PostgresSpec'
expect_rejected "an unquoted exclusion" supervision/testQuick -marcel.test.SlowSpec
expect_rejected "an unquoted suite in the empty package" coverageReport/test FooSpec

printf 'scripts/sbt.sh tests passed.\n'
