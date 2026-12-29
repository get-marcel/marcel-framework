#!/usr/bin/env bash
# Usage: check-row-samples.sh [<base-ref>]  (default: origin/main)
# Warns when code that decides a stored value changes and no row sample does.
set -euo pipefail
cd "$(dirname "$0")"

BASE_REF="${1:-origin/main}"
SAMPLES="framework/jvm/resources/marcel-rows/samples.json"
ROW_CODE=(
  framework/jvm/auth/UserCredential.scala
  framework/jvm/platform/StoredFileRefPlatform.scala
  framework/jvm/platform/platformUrlOriginParser.scala
  framework/jvm/runtime/ReplayedLog.scala
  framework/jvm/runtime/db/EntityTable.scala
  framework/jvm/runtime/db/EntityTableReader.scala
  framework/jvm/runtime/db/EntityTableRepo.scala
  framework/jvm/runtime/db/EntityTables.scala
  framework/jvm/runtime/db/GroupColumns.scala
  framework/jvm/runtime/db/KeyTable.scala
  framework/jvm/runtime/db/RecordColumns.scala
  framework/jvm/runtime/db/RowQuery.scala
  framework/jvm/runtime/db/StoredEntities.scala
  framework/jvm/runtime/db/TableRows.scala
  framework/jvm/runtime/db/TablesUpdate.scala
  framework/jvm/runtime/db/UndecodedRows.scala
  framework/shared/appaccess/BuilderBootstrap.scala
  framework/shared/appaccess/MembershipKey.scala
  framework/shared/appaccess/membership.scala
  framework/shared/async/asyncAuthority.scala
  framework/shared/async/asyncDataSemantics.scala
  framework/shared/codec
  framework/shared/core/ids.scala
  framework/shared/core/types.scala
  framework/shared/effects/ExecutionLink.scala
  framework/shared/effects/ManualParkReason.scala
  framework/shared/effects/TrackedEffect.scala
  framework/shared/effects/TrackedEffectKey.scala
  framework/shared/effects/autoReconciliation.scala
  framework/shared/entity/StoredFileRef.scala
  framework/shared/entity/Uniqueness.scala
  framework/shared/entity/User.scala
  framework/shared/entity/UserKey.scala
  framework/shared/evolution
  framework/shared/jobs/Carrier.scala
  framework/shared/jobs/EffectJob.scala
  framework/shared/jobs/TrackedJob.scala
  framework/shared/jobs/TrackedJobKey.scala
  framework/shared/policy/EntityRecordPolicy.scala
  framework/shared/policy/PermissionScopes.scala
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
base="$(git merge-base "$BASE_REF" HEAD)"
in_base="$(git ls-tree --name-only "$base" -- "$SAMPLES")"
base_samples='{}'
[ -z "$in_base" ] || base_samples="$(git show "$base:$SAMPLES")"
shows_change="$(git show "HEAD:$SAMPLES" | jq --argjson base "$base_samples" '
  . as $head | $base + $head | keys
  | any(. as $entity
      | $head[$entity].current != ($base[$entity].current // $head[$entity].first))')"
[ "$shows_change" = "false" ] || exit 0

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
