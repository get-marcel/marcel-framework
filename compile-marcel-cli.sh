#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

# The CLI compiles against the framework JAR rather than its sources.
bash marcel-cli/ensure-framework-jar.sh
exec scripts/sbt.sh marcelCli/compile
