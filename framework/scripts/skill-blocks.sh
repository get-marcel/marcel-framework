#!/usr/bin/env bash
# MARCEL_SKILL_BLOCKS_CLASSPATH reuses a built tool without build.sbt.
set -euo pipefail
cd "$(dirname "$0")/../.."

if [ -z "${MARCEL_SKILL_BLOCKS_CLASSPATH:-}" ]; then
  scripts/sbt.sh skillBlocks/runtimeClasspathFile >&2
  MARCEL_SKILL_BLOCKS_CLASSPATH="$(cat target/skillBlocks.classpath)"
fi
exec java -cp "$MARCEL_SKILL_BLOCKS_CLASSPATH" skillblocks.runSkillBlocks "$@"
