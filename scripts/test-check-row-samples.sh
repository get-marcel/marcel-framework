#!/usr/bin/env bash
set -euo pipefail

repository_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture_root="$(mktemp -d)"
trap 'rm -rf "$fixture_root"' EXIT

cd "$repository_root"
git ls-files -- framework/jvm framework/shared | while read -r file; do
  mkdir -p "$fixture_root/$(dirname "$file")"
  echo base > "$fixture_root/$file"
done
cp check-row-samples.sh "$fixture_root/"

cd "$fixture_root"
git init -q
git config user.name test
git config user.email test@example.com
git config commit.gpgsign false
git add -A
git commit -qm base
git branch base

row_code=framework/shared/write/Projection.scala
samples=framework/jvm/resources/marcel-rows/samples.json

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  exit 1
}

# warning_after <changed files>: what the check says of one commit on the base.
warning_after() {
  git checkout -q -B change base
  for file in "$@"; do echo changed > "$file"; done
  git add -A
  git commit -qm change
  GITHUB_ACTIONS=true ./check-row-samples.sh base
}

[ -z "$(warning_after framework/jvm/runtime/Runtime.scala)" ] ||
  fail "code that decides no stored value gave a warning"
[[ "$(warning_after "$row_code")" == "::warning file=$row_code,"* ]] ||
  fail "row code without a changed sample gave no warning"
[ -z "$(warning_after "$row_code" "$samples")" ] ||
  fail "row code with a changed sample gave a warning"

git checkout -q -B change base
git rm -q "$row_code"
git commit -qm removed
if ./check-row-samples.sh base > /dev/null 2>&1; then
  fail "a listed file that is gone passed"
fi

echo "check-row-samples: ok"
