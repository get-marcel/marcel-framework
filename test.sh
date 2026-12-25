#!/usr/bin/env bash
# Usage: test.sh [<suite glob>...]
set -euo pipefail
cd "$(dirname "$0")"

test_task() {
  if [ "$#" -eq 1 ]; then echo "$1/test"; else echo "$1/testOnly ${*:2}"; fi
}

bash marcel-cli/ensure-framework-jar.sh
for project in frameworkTests frameworkJS marcelCli; do
  echo "=== $project ==="
  scripts/sbt.sh "$(test_task "$project" "$@")"
done
