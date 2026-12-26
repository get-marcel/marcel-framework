#!/usr/bin/env bash
# Regenerates the committed notices of the libraries apps and the SDK contain.
set -euo pipefail
cd "$(dirname "$0")"
exec scripts/sbt.sh thirdPartyLibraries
