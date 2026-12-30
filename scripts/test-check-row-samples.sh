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
samples=framework/jvm/resources/marcel-rows/samples.json
echo '{"text":{"first":"1","current":"2"}}' > "$fixture_root/$samples"

cd "$fixture_root"
git init -q
git config user.name test
git config user.email test@example.com
git config commit.gpgsign false
git add -A
git commit -qm base
git branch base

row_code=framework/shared/write/Projection.scala

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  exit 1
}

# warning_after <changed file> [<samples>]: what the check says of one commit.
warning_after() {
  git checkout -q -B change base
  echo changed > "$1"
  mkdir -p "$(dirname "$samples")"
  [ "$#" -eq 1 ] || echo "$2" > "$samples"
  git add -A
  git commit -qm change
  GITHUB_ACTIONS=true ./check-row-samples.sh base
}

[ -z "$(warning_after framework/jvm/runtime/Runtime.scala)" ] ||
  fail "code that decides no stored value gave a warning"
[[ "$(warning_after "$row_code")" == "::warning file=$row_code,"* ]] ||
  fail "row code without a changed sample gave no warning"
text='"text":{"first":"1","current":"2"}'
[[ "$(warning_after "$row_code" "{$text,\"new\":{\"first\":\"1\",\"current\":\"1\"}}")" == "::warning "* ]] ||
  fail "row code with only a new sample gave no warning"
[ -z "$(warning_after "$row_code" "{$text,\"new\":{\"first\":\"1\",\"current\":\"2\"}}")" ] ||
  fail "row code with a new sample that changed since gave a warning"
[ -z "$(warning_after "$row_code" '{"text":{"first":"1","current":"3"}}')" ] ||
  fail "row code with a changed sample gave a warning"

git checkout -q -B change base
git rm -q "$row_code"
git commit -qm removed
if ./check-row-samples.sh base > /dev/null 2>&1; then
  fail "a listed file that is gone passed"
fi

git branch with-samples base
git checkout -q -B without-samples base
git rm -q "$samples"
git commit -qm "no samples"
git branch -f base
[[ "$(warning_after "$row_code" '{"text":{"first":"1","current":"1"}}')" == "::warning "* ]] ||
  fail "row code with the first samples gave no warning"

git branch -f base with-samples
samples_object="$(git rev-parse "base:$samples")"
warning_after "$row_code" '{"text":{"first":"1","current":"3"}}' > /dev/null
rm -f ".git/objects/${samples_object:0:2}/${samples_object:2}"
if ./check-row-samples.sh base > /dev/null 2>&1; then
  fail "samples of the base that cannot be read passed"
fi

echo "check-row-samples: ok"
