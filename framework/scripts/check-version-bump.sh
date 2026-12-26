#!/usr/bin/env bash
# Published versions are immutable, so changed artifact contents require a new
# framework/version.txt value rather than silently diverging under an old pin.
# Usage: check-version-bump.sh [<base-ref>]   (default: origin/main)
# Diffs against the merge-base with <base-ref>, mirroring what a PR merge
# would introduce. Portable bash 3.2 (macOS).
set -euo pipefail
cd "$(dirname "$0")/../.."  # repo root

BASE_REF="${1:-origin/main}"

# The paths the dev version hash covers.
ARTIFACT_PATHS=()
while IFS= read -r input; do
  ARTIFACT_PATHS+=("framework/$input")
done < <(bash framework/scripts/framework-version.sh inputs)
if [ "${#ARTIFACT_PATHS[@]}" -eq 0 ]; then
  echo "ERROR: framework-version.sh listed no inputs; the guard would pass vacuously" >&2
  exit 1
fi

VERSION_FILE="framework/version.txt"

# Fail loud if the layout moved — a wrong path would pass vacuously and
# silently defeat the guard.
for p in "${ARTIFACT_PATHS[@]}" "$VERSION_FILE"; do
  if [ ! -e "$p" ]; then
    echo "ERROR: expected path not found: $p (framework layout moved? update this script)" >&2
    exit 1
  fi
done

base=$(git merge-base "$BASE_REF" HEAD) || {
  echo "ERROR: cannot resolve merge-base with $BASE_REF (shallow clone? fetch more history)" >&2
  exit 1
}

# Rename detection would fetch blobs that CI's blob-less clone cannot.
changed=$(git diff --name-only --no-renames "$base"...HEAD -- "${ARTIFACT_PATHS[@]}")
if [ -z "$changed" ]; then
  echo "✓ no published-framework changes vs $BASE_REF — no bump required"
  exit 0
fi

if git diff --name-only --no-renames "$base"...HEAD -- "$VERSION_FILE" | grep -q .; then
  echo "✓ framework changed and $VERSION_FILE bumped ($(cat "$VERSION_FILE"))"
  exit 0
fi

echo "ERROR: this change touches the published framework but does not bump $VERSION_FILE:"
printf '%s\n' "$changed" | sed 's/^/  /'
echo
echo "Published versions are immutable — without a bump the merged content never"
echo "gets published and the version label becomes ambiguous (two contents, one"
echo "version). Bump $VERSION_FILE (current: $(cat "$VERSION_FILE")):"
echo "  before 1.0, minor = an existing app must change (code, configuration or data)"
echo "  or behaves differently, patch = everything else."
exit 1
