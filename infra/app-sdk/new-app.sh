#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
die() { echo "marcel new: $*" >&2; exit 1; }

[ "$#" -eq 1 ] && [[ "$1" != -* ]] || die "usage: marcel new PATH"
if [ -e "$1" ] && { [ ! -d "$1" ] || [ -n "$(ls -A "$1")" ]; }; then
  die "$1 already exists and is not an empty directory"
fi
mkdir -p "$1"
APP="$(cd "$1" && pwd)"

source "$ROOT/framework/scripts/use-framework-repository.sh"
VERSION_KIND="$(framework_version_kind)"
cp -R "$ROOT/framework/.skeleton/." "$ROOT/infra/app-sdk/new-app/." "$APP/"
# Agents load AGENTS.md by themselves; a guide they must open gets cut.
{ echo; cat "$ROOT/framework/APP-CODER-AGENTS.md"; } >> "$APP/AGENTS.md"
bash "$ROOT/framework/scripts/framework-version.sh" render "$VERSION_KIND" "$APP"

echo "created $APP"
printf 'next: cd %q && %q dev\n' "$APP" "$ROOT/marcel"
