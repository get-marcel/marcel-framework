#!/usr/bin/env bash
# Called by deploy.sh, which reads the options.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
WORKSPACE="${1:?usage: deploy-to-cloud.sh <workspace> <name or empty>}"
NAME="${2:-}"

# Before the build, so that a missing sign-in or a taken name shows at once.
"$ROOT/marcel" cloud prepare --workspace "$WORKSPACE" ${NAME:+--name "$NAME"}
bash "$ROOT/infra/app-sdk/build-image.sh" --workspace "$WORKSPACE"

BUNDLE_DIRECTORY="$(mktemp -d)"
trap 'rm -rf "$BUNDLE_DIRECTORY"' EXIT
BUNDLE="$BUNDLE_DIRECTORY/app.tar.gz"
# Without the variable, macOS adds a ._ file for each file.
COPYFILE_DISABLE=1 tar -czf "$BUNDLE" -C "$WORKSPACE/dist" app.jar web
"$ROOT/marcel" cloud publish --workspace "$WORKSPACE" --bundle "$BUNDLE"
