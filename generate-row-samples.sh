#!/usr/bin/env bash
# Regenerates the digests of what the framework stores for its row samples. When
# one of them changes, every app computes its tables from the log again at its
# next deploy: see docs/adr/0008-framework-rows.md.
set -euo pipefail
cd "$(dirname "$0")"
exec scripts/sbt.sh \
  "frameworkTests/Test/runMain marcel.test.GenerateRowSamples $PWD/framework/jvm/resources/marcel-rows/samples.json"
