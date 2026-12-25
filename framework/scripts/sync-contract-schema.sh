#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
# The marcel CLI finds these as siblings of the contract's schema.
SCHEMAS=(
  "app-contract.schema.json"
  "app-contract-translation.schema.json"
  "structured-requirements.schema.json"
)
SKELETON="$ROOT/framework/.skeleton"

if [[ "${1:-}" == "--check" ]]; then
  for schema in "${SCHEMAS[@]}"; do
    cmp -s "$ROOT/framework/contract/$schema" "$SKELETON/.studio/$schema" || {
      echo "Contract schema copy is stale: $SKELETON/.studio/$schema" >&2
      exit 1
    }
  done
else
  for schema in "${SCHEMAS[@]}"; do
    cp "$ROOT/framework/contract/$schema" "$SKELETON/.studio/$schema"
  done
fi
