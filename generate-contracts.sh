#!/usr/bin/env bash
# Regenerates the committed OpenAPI document of the endpoints every app serves.
set -euo pipefail
cd "$(dirname "$0")"
exec scripts/sbt.sh \
  "contractsGenerator/run $PWD/contracts/openapi/framework-app-served.openapi.json"
