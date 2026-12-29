#!/usr/bin/env bash
# Regenerates the committed digests of what the framework stores for its samples.
set -euo pipefail
cd "$(dirname "$0")"
exec scripts/sbt.sh \
  "frameworkTests/Test/runMain marcel.test.GenerateRowSamples $PWD/framework/jvm/resources/marcel-rows/samples.json"
