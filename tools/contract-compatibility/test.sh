#!/usr/bin/env bash
# shellcheck disable=SC2016 # the $ in jq programs is jq syntax
# Each case runs the check in a throwaway repository with fixture documents.
set -euo pipefail
TOOL_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$TOOL_DIR/../.." && pwd)"
BASE_DOCUMENT="$TOOL_DIR/fixtures/base.openapi.json"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

command -v jq >/dev/null || {
  echo "jq is required" >&2
  exit 1
}

git_in() {
  local repo="$1"
  shift
  git -C "$repo" -c user.name=fixture -c user.email=fixture@example.invalid \
    -c commit.gpgsign=false "$@"
}

# write_directions <case> <direction table rows>
write_directions() {
  printf '%s\n' "$2" >"$WORK/$1/tools/contract-compatibility/directions.txt"
}

# Creates a repository on main holding the check and a fixture direction table.
new_repo() {
  local repo="$WORK/$1"
  mkdir -p "$repo/tools/contract-compatibility" "$repo/contracts/openapi"
  cp "$REPO_ROOT/check-contract-compatibility.sh" "$repo/"
  cp "$TOOL_DIR"/*.levels "$repo/tools/contract-compatibility/"
  write_directions "$1" 'framework inverted-app-served
controller-admin forward
internal inverted
internal forward'
  git_in "$repo" init --quiet --initial-branch=main
  git_in "$repo" add --all
  git_in "$repo" commit --quiet --message "check"
}

# commit_document <case> <document> <jq edit of the base fixture>
commit_document() {
  local repo="$WORK/$1" document="$2" edit="$3"
  jq "$edit" "$BASE_DOCUMENT" >"$repo/contracts/openapi/$document.openapi.json"
  git_in "$repo" add --all
  git_in "$repo" commit --quiet --message "$document"
}

start_pr() {
  git_in "$WORK/$1" checkout --quiet -b pr
}

# expect_check <pass|fail> <case> [<line the output must contain>...]
expect_check() {
  local expected="$1" case_name="$2" actual expected_line
  shift 2
  if bash "$WORK/$case_name/check-contract-compatibility.sh" main >"$WORK/$case_name.log" 2>&1; then
    actual=pass
  else
    actual=fail
  fi
  if [ "$actual" != "$expected" ]; then
    cat "$WORK/$case_name.log" >&2
    echo "FAIL: $case_name expected $expected, got $actual" >&2
    exit 1
  fi
  for expected_line in "$@"; do
    if ! grep -qxF "$expected_line" "$WORK/$case_name.log"; then
      cat "$WORK/$case_name.log" >&2
      echo "FAIL: $case_name output lacks: $expected_line" >&2
      exit 1
    fi
  done
  echo "ok: $case_name ($expected)"
}

# check_pr_edit <expected> <case> <document> <jq edit in the PR> [<line>...]
check_pr_edit() {
  local expected="$1" case_name="$2" document="$3" edit="$4"
  shift 4
  new_repo "$case_name"
  commit_document "$case_name" "$document" .
  start_pr "$case_name"
  commit_document "$case_name" "$document" "$edit"
  expect_check "$expected" "$case_name" "$@"
}

# check_bad_direction_row <case> <row> <expected error line>
check_bad_direction_row() {
  local case_name="$1" row="$2" expected_line="$3"
  new_repo "$case_name"
  start_pr "$case_name"
  write_directions "$case_name" "$row"
  commit_document "$case_name" controller-admin .
  expect_check fail "$case_name" "$expected_line"
}

forward_header='== internal: forward (an older reader meets this PR'"'"'s provider; changes read merge base -> PR) =='
inverted_header='== internal: inverted (this PR'"'"'s reader meets an older provider; changes read PR -> merge base) =='

optional_field_added='.components.schemas.User.properties.name = {"type": ["string", "null"]}'
required_field_added='.components.schemas.User.properties.name = {"type": "string"}
  | .components.schemas.User.required += ["name"]'
required_field_made_optional='.components.schemas.GrantSignedIn.required -= ["token"]'
variant_removed='.components.schemas.Grant.oneOf -= [{"$ref": "#/components/schemas/GrantClaimed"}]
  | del(.components.schemas.Grant.discriminator.mapping.Claimed)
  | del(.components.schemas.GrantClaimed)'
variant_added='.components.schemas.GrantPending = {
    "title": "GrantPending", "type": "object", "required": ["kind"],
    "properties": {"kind": {"type": "string", "const": "Pending"}}}
  | .components.schemas.Grant.oneOf += [{"$ref": "#/components/schemas/GrantPending"}]
  | .components.schemas.Grant.discriminator.mapping.Pending = "#/components/schemas/GrantPending"'
enum_value_removed='.components.schemas.LoginMethod.enum -= ["google"]'
enum_value_added='.components.schemas.LoginMethod.enum += ["github"]'
success_status_added='.paths["/grants/{id}"].get.responses["202"] = {
  "description": "", "content": {"application/json": {"schema": {"$ref": "#/components/schemas/User"}}}}'
endpoint_added='.paths["/grants/{id}/status"] = {"get": (.paths["/grants/{id}"].get | .operationId = "grantStatus")}'
method_added='.paths["/grants/{id}"].delete = (.paths["/grants/{id}"].get | .operationId = "deleteGrant")'
request_field_required='.components.schemas.GrantRequest.required += ["password"]'
required_request_field_removed='.components.schemas.GrantRequest.required -= ["email"]
  | del(.components.schemas.GrantRequest.properties.email)'

check_pr_edit pass optional-field-added-both-directions internal "$optional_field_added" \
  "$inverted_header" "$forward_header"
check_pr_edit fail required-field-added-inverted framework "$required_field_added" \
  "BREAKING: framework (inverted-app-served)"
check_pr_edit pass required-field-added-forward controller-admin "$required_field_added"
check_pr_edit fail required-field-made-optional-forward controller-admin \
  "$required_field_made_optional" "BREAKING: controller-admin (forward)"
check_pr_edit fail variant-removed-inverted framework "$variant_removed" \
  "BREAKING: framework (inverted-app-served)"
check_pr_edit fail enum-value-removed-inverted framework "$enum_value_removed" \
  "BREAKING: framework (inverted-app-served)"
check_pr_edit fail variant-added-forward controller-admin "$variant_added" \
  "BREAKING: controller-admin (forward)"
check_pr_edit pass variant-added-inverted framework "$variant_added"
check_pr_edit fail enum-value-added-forward controller-admin "$enum_value_added" \
  "BREAKING: controller-admin (forward)"
check_pr_edit pass enum-value-added-inverted framework "$enum_value_added"
check_pr_edit pass success-status-added-inverted framework "$success_status_added"
check_pr_edit fail success-status-added-forward controller-admin "$success_status_added" \
  "BREAKING: controller-admin (forward)"
check_pr_edit fail success-status-added-internal internal "$success_status_added" \
  "BREAKING: internal (forward)" "FAILED: internal(forward)"
check_pr_edit pass endpoint-added-inverted-framework framework "$endpoint_added"
check_pr_edit pass method-added-inverted-framework framework "$method_added"
check_pr_edit fail endpoint-added-inverted-internal internal "$endpoint_added" \
  "BREAKING: internal (inverted)" "FAILED: internal(inverted)"
check_pr_edit fail variant-added-internal internal "$variant_added" \
  "$inverted_header" "BREAKING: internal (forward)" "FAILED: internal(forward)"
check_pr_edit fail variant-removed-internal internal "$variant_removed" \
  "$forward_header" "BREAKING: internal (inverted)" "FAILED: internal(inverted)"
check_pr_edit fail required-field-added-internal internal "$required_field_added" \
  "BREAKING: internal (inverted)" "FAILED: internal(inverted)"
check_pr_edit fail variant-replaced-internal internal "$variant_removed | $variant_added" \
  "FAILED: internal(inverted) internal(forward)"

new_repo new-document
start_pr new-document
commit_document new-document controller-admin "$variant_added"
expect_check pass new-document "== controller-admin: new document, nothing to compare =="

new_repo undeclared-document
start_pr undeclared-document
commit_document undeclared-document unknown .
expect_check fail undeclared-document "FAILED: unknown(undeclared)"

new_repo removed-document
commit_document removed-document controller-admin .
start_pr removed-document
git_in "$WORK/removed-document" rm --quiet contracts/openapi/controller-admin.openapi.json
git_in "$WORK/removed-document" commit --quiet --message "remove"
expect_check fail removed-document "FAILED: controller-admin(removed)"

new_repo compares-with-merge-base
commit_document compares-with-merge-base controller-admin .
start_pr compares-with-merge-base
commit_document compares-with-merge-base controller-admin "$optional_field_added"
git_in "$WORK/compares-with-merge-base" checkout --quiet main
commit_document compares-with-merge-base controller-admin "$enum_value_removed"
git_in "$WORK/compares-with-merge-base" checkout --quiet pr
expect_check pass compares-with-merge-base


check_pr_edit fail request-field-required-forward controller-admin "$request_field_required" \
  "BREAKING: controller-admin (forward)"
check_pr_edit pass request-field-required-inverted framework "$request_field_required"
check_pr_edit fail required-request-field-removed-inverted framework \
  "$required_request_field_removed" "BREAKING: framework (inverted-app-served)"
check_pr_edit pass required-request-field-removed-forward controller-admin \
  "$required_request_field_removed"

endpoint_removed='del(.paths["/grants/{id}"])'
check_pr_edit fail endpoint-removed-forward controller-admin "$endpoint_removed" \
  "BREAKING: controller-admin (forward)"

new_repo deprecated-endpoint-removed-forward
commit_document deprecated-endpoint-removed-forward controller-admin \
  '.paths["/grants/{id}"].get.deprecated = true'
start_pr deprecated-endpoint-removed-forward
commit_document deprecated-endpoint-removed-forward controller-admin "$endpoint_removed"
expect_check pass deprecated-endpoint-removed-forward

# Runs on the merge commit a pull_request workflow checks out by default.
# check_merge_ref <expected> <case> <PR edit> <main edit> <merge edit> [<line>]
check_merge_ref() {
  local expected="$1" case_name="$2" pr_edit="$3" main_edit="$4" merge_edit="$5"
  local repo="$WORK/$2" merge_commit
  shift 5
  new_repo "$case_name"
  commit_document "$case_name" controller-admin .
  start_pr "$case_name"
  commit_document "$case_name" controller-admin "$pr_edit"
  git_in "$repo" checkout --quiet main
  jq "$main_edit" "$BASE_DOCUMENT" >"$repo/contracts/openapi/controller-admin.openapi.json"
  git_in "$repo" commit --quiet --all --message "main moves on"
  git_in "$repo" checkout --quiet --detach main
  jq "$merge_edit" "$BASE_DOCUMENT" \
    >"$repo/contracts/openapi/controller-admin.openapi.json"
  git_in "$repo" add --all
  merge_commit="$(git_in "$repo" commit-tree -p main -p pr -m "merge pr into main" \
    "$(git_in "$repo" write-tree)")"
  git_in "$repo" checkout --quiet --detach "$merge_commit"
  expect_check "$expected" "$case_name" "$@"
}

check_merge_ref fail merge-ref-flags-pr-break "$variant_added" "$optional_field_added" \
  "$optional_field_added | $variant_added" "BREAKING: controller-admin (forward)"
check_merge_ref pass merge-ref-skips-base-break "$optional_field_added" "$enum_value_added" \
  "$enum_value_added | $optional_field_added"
check_merge_ref pass merge-ref-skips-break-already-on-base "$variant_added" "$variant_added" \
  "$variant_added"

new_repo pr-direction-row-applies-after-merge
commit_document pr-direction-row-applies-after-merge controller-admin .
start_pr pr-direction-row-applies-after-merge
write_directions pr-direction-row-applies-after-merge 'controller-admin inverted'
commit_document pr-direction-row-applies-after-merge controller-admin "$variant_added"
expect_check fail pr-direction-row-applies-after-merge "BREAKING: controller-admin (forward)" \
  "NOTE: controller-admin's rows changed in this PR; they apply once it merges"

new_repo pr-levels-apply-after-merge
commit_document pr-levels-apply-after-merge controller-admin .
start_pr pr-levels-apply-after-merge
: >"$WORK/pr-levels-apply-after-merge/tools/contract-compatibility/forward.levels"
commit_document pr-levels-apply-after-merge controller-admin "$success_status_added"
expect_check fail pr-levels-apply-after-merge "BREAKING: controller-admin (forward)"

new_repo merge-base-without-row
commit_document merge-base-without-row unlisted .
start_pr merge-base-without-row
write_directions merge-base-without-row 'unlisted forward'
commit_document merge-base-without-row unlisted "$variant_added"
expect_check fail merge-base-without-row "BREAKING: unlisted (forward)"

check_bad_direction_row unknown-direction 'controller-admin backward' \
  "ERROR: tools/contract-compatibility/directions.txt:1 has the unknown direction 'backward'"
check_bad_direction_row one-column 'controller-admin' \
  "ERROR: tools/contract-compatibility/directions.txt:1 needs exactly 2 columns"
check_bad_direction_row three-columns 'controller-admin forward forward.levels' \
  "ERROR: tools/contract-compatibility/directions.txt:1 needs exactly 2 columns"

new_repo unreadable-document
commit_document unreadable-document controller-admin .
start_pr unreadable-document
echo 'not json' >"$WORK/unreadable-document/contracts/openapi/controller-admin.openapi.json"
git_in "$WORK/unreadable-document" commit --quiet --all --message "unreadable"
expect_check fail unreadable-document "ERROR: oasdiff could not compare controller-admin (forward)"
