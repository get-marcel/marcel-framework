#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
OUT="${1:?usage: build-sdk.sh <outdir>}"
mkdir -p "$OUT"
OUT="$(cd "$OUT" && pwd)"

# The repository's own layout, so its scripts run in the SDK unchanged.
PACKED=(LICENSE LICENSES THIRD-PARTY-NOTICES.md
  marcel marcel-cli/help infra/build-app.sh infra/compile-views.sh infra/package-views.sh infra/tailwind.sh infra/app-sdk infra/app-image
  framework/version.txt framework/app-project framework/contract
  framework/APP-CODER-AGENTS.md framework/API-CHEATSHEET.md framework/api-cheatsheet
  framework/.skeleton framework/js
  framework/shared framework/vendor framework/jvm/resources/marcel-ui
  framework/scripts/framework-version.sh
  framework/scripts/use-framework-repository.sh)
LOCAL_EDITS="$(git status --porcelain -- "${PACKED[@]}" marcel-cli)"
[ -z "$LOCAL_EDITS" ] \
  || { echo "build-sdk: uncommitted changes:"$'\n'"$LOCAL_EDITS" >&2; exit 1; }

VERSION_TOOL=framework/scripts/framework-version.sh
# Fails when the sources of the framework jars differ from HEAD.
bash "$VERSION_TOOL" fingerprint >/dev/null
VERSION="$(bash "$VERSION_TOOL" print --release)"

STAGE="$(mktemp -d "$OUT/stage.XXXXXX")"
trap 'rm -rf "$STAGE"' EXIT
SDK="$STAGE/marcel-sdk"
mkdir -p "$SDK/sdk"

git archive HEAD -- "${PACKED[@]}" | tar -x -C "$SDK"
git rev-parse HEAD > "$SDK/sdk/commit"
mv "$SDK/infra/app-sdk/README.md" "$SDK/README.md"

bash "$VERSION_TOOL" publish --release "$SDK/sdk/maven"
bash marcel-cli/build-assembly.sh "$SDK/sdk/marcel-cli.jar"
rm "$SDK/sdk/marcel-cli.jar.fingerprint"

ARCHIVE="$OUT/marcel-sdk-$VERSION.tar.gz"
tar -czf "$ARCHIVE" -C "$STAGE" marcel-sdk
echo "$ARCHIVE"
