#!/usr/bin/env bash
set -euo pipefail
exec "$(dirname "$0")/scripts/sbt.sh" frameworkViews/compile
