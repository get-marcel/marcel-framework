#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

# Agents run this unattended; a hung formatter must not run for hours.
readonly formatter_timeout_seconds=300
if command -v timeout >/dev/null; then
  timeout_command=timeout
elif command -v gtimeout >/dev/null; then
  timeout_command=gtimeout
else
  echo "fmt-changed-files.sh needs GNU timeout; install it with: brew install coreutils" >&2
  exit 1
fi

run_formatter() {
  local exit_status=0
  "$timeout_command" --kill-after=10 "$formatter_timeout_seconds" "$@" || exit_status=$?
  if [[ "$exit_status" -eq 124 || "$exit_status" -eq 137 ]]; then
    echo "fmt-changed-files.sh: '$1' ran longer than ${formatter_timeout_seconds}s and was" \
      "killed." >&2
  fi
  return "$exit_status"
}

# Include untracked files; omit deleted paths that formatters cannot open.
scala_paths=()
while IFS= read -r -d '' changed_path; do
  case "$changed_path" in
    # Attested by manifest hashes: reformatting would invalidate the fixture.
    marcel-cli/test/fixtures/breaker-manifest/*) ;;
    *.scala) scala_paths+=("$changed_path") ;;
  esac
done < <(
  git diff --name-only --diff-filter=ACMR -z HEAD
  git ls-files --others --exclude-standard -z
)

if [[ ${#scala_paths[@]} -eq 0 ]]; then
  echo "No changed Scala files to format."
  exit 0
fi
run_formatter scripts/sbt.sh "scalafmtOnly ${scala_paths[*]}"
