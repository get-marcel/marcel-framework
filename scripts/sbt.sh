#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

usage() {
  cat >&2 <<'EOF'
usage: scripts/sbt.sh <command>...
Each argument is one sbt command; quote a command together with its arguments:
  scripts/sbt.sh "frameworkTests/testOnly marcel.test.FooSpec"
MARCEL_SBT_BATCH=1 runs a fresh JVM. scripts/sbt.sh shutdown stops the server.
EOF
}

if [ "$#" -eq 0 ]; then
  usage
  exit 2
fi

if [ "$*" = "shutdown" ]; then
  exec sbt --client shutdown
fi

# Only a project/task may follow a bare test task; other words may be suites.
test_task='^([^[:space:]]*/)?(test|testOnly|testQuick)$'
scoped_command='^[^[:space:]]+/'
previous=""
for command in "$@"; do
  if [[ "$previous" =~ $test_task && ! "$command" =~ $scoped_command ]]; then
    echo "scripts/sbt.sh: '$previous' runs every suite; quote '$command' with it" >&2
    usage
    exit 2
  fi
  previous="$command"
done

commands="$1"
shift
for command in "$@"; do commands="$commands; $command"; done
if [ "${MARCEL_SBT_BATCH:-}" = "1" ]; then
  exec sbt --server --batch "$commands"
fi
exec sbt --client "$commands"
