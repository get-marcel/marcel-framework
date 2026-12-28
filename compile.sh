#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

echo "=== Generated guidance ==="
python3 framework/scripts/gen-api-cheatsheet.py --check
python3 framework/scripts/gen-ui-kit.py --check
python3 framework/scripts/compile-guidance.py --check
python3 framework/scripts/check-guidance.py --self-test
framework/scripts/sync-contract-schema.sh --check

echo "=== Scala complexity guardrail ==="
scripts/sbt.sh "scalaComplexity/runMain checkScalaComplexity --self-test" \
  "scalaComplexity/runMain checkScalaComplexity --check framework/shared framework/jvm marcel-cli"

echo "=== Framework (JVM and Scala.js) and browser fixtures ==="
scripts/sbt.sh frameworkJVM/compile frameworkJS/compile frameworkViews/compile \
  pageModelNavigationBrowser/compile nativeInputFeedbackBrowser/compile serverPageBrowser/compile

echo "=== Marcel CLI ==="
# The CLI compiles against the framework jar rather than its sources.
bash marcel-cli/ensure-framework-jar.sh
scripts/sbt.sh marcelCli/compile
