#!/usr/bin/env bash
# Writes the app's framework files. Only the run that holds the app calls it.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
WORKSPACE="${1:?usage: write-project.sh <absolute workspace dir>}"

source "$ROOT/framework/scripts/use-framework-repository.sh"
VERSION_KIND="$(framework_version_kind)"
bash "$ROOT/framework/scripts/framework-version.sh" render "$VERSION_KIND" "$WORKSPACE" >/dev/null
# The Tailwind configuration reads the framework's classes through this link.
rm -rf "$WORKSPACE/.framework-sources"
ln -s "$ROOT/framework" "$WORKSPACE/.framework-sources"
