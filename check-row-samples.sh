#!/usr/bin/env bash
# Usage: check-row-samples.sh [<base-ref>]  (default: origin/main)
# Warns when code that decides a stored value changed and no digest of the row
# samples did. It fails only when a listed path is gone.
set -euo pipefail
cd "$(dirname "$0")"

BASE_REF="${1:-origin/main}"
SAMPLES="framework/jvm/resources/marcel-rows/samples.json"
ROW_CODE=(
  framework/jvm/platform/StoredFileRefPlatform.scala
  framework/jvm/platform/platformUrlOriginParser.scala
  framework/jvm/runtime/db/EntityTable.scala
  framework/jvm/runtime/db/EntityTableReader.scala
  framework/jvm/runtime/db/GroupColumns.scala
  framework/jvm/runtime/db/KeyTable.scala
  framework/jvm/runtime/db/RecordColumns.scala
  framework/jvm/runtime/db/StoredEntities.scala
  framework/jvm/runtime/db/UndecodedRows.scala
  framework/shared/appaccess/MembershipKey.scala
  framework/shared/codec
  framework/shared/core/types.scala
  framework/shared/effects/TrackedEffectKey.scala
  framework/shared/entity/StoredFileRef.scala
  framework/shared/entity/UserKey.scala
  framework/shared/evolution
  framework/shared/jobs/TrackedJobKey.scala
  framework/shared/policy/EntityRecordPolicy.scala
  framework/shared/read/ColumnForm.scala
  framework/shared/read/RowGrouping.scala
  framework/shared/read/RowLookup.scala
  framework/shared/read/StoredField.scala
  framework/shared/read/StoredForm.scala
  framework/shared/read/StoredScalar.scala
  framework/shared/rules/Invariants.scala
  framework/shared/values
  framework/shared/write/EntityTimestamps.scala
  framework/shared/write/Projection.scala
)

git ls-files --error-unmatch -- "$SAMPLES" "${ROW_CODE[@]}" > /dev/null
changed="$(git diff --name-only "$BASE_REF...HEAD" -- "${ROW_CODE[@]}")"
[ -n "$changed" ] || exit 0
git diff --quiet "$BASE_REF...HEAD" -- "$SAMPLES" || exit 0

message="Row code changed, but what the framework stores for its samples did not."
message+=" If this can store another value, show it in an existing sample"
message+=" (docs/adr/0008-framework-rows.md)."
first="$(head -n 1 <<< "$changed")"
if [ "${GITHUB_ACTIONS:-}" = "true" ]; then
  echo "::warning file=$first,title=Is a row sample missing?::$message"
else
  echo "warning: $message" >&2
fi
echo "$changed"
