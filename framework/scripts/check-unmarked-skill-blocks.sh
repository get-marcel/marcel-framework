#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."

BASELINE="framework/scripts/.skill-snippets/unmarked-blocks.txt"
SKILLS_DIR="framework/.skeleton/.agents/skills"
SKILL_BLOCKS="framework/scripts/skill-blocks.sh"

if [ $# -gt 1 ]; then
  echo "usage: $0 [--print | <base-ref>]" >&2
  exit 2
fi
MODE_OR_BASE_REF="${1:-}"

if [ "$MODE_OR_BASE_REF" = "--print" ]; then
  exec bash "$SKILL_BLOCKS" print-baseline "$SKILLS_DIR"
fi

if [ ! -f "$BASELINE" ]; then
  echo "ERROR: baseline not found: $BASELINE" >&2
  exit 1
fi

if [ -z "$MODE_OR_BASE_REF" ]; then
  bash "$SKILL_BLOCKS" check "$SKILLS_DIR" "$BASELINE"
  exit 0
fi

base="$(git merge-base "$MODE_OR_BASE_REF" HEAD)" || {
  echo "ERROR: cannot resolve merge-base with $MODE_OR_BASE_REF (shallow clone? fetch more history)" >&2
  exit 1
}
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
git archive "$base" "$SKILLS_DIR" | tar -x -C "$WORK" || {
  echo "ERROR: cannot read $SKILLS_DIR at $base" >&2
  exit 1
}
bash "$SKILL_BLOCKS" check "$SKILLS_DIR" "$BASELINE" "$base" "$WORK/$SKILLS_DIR"
echo "✓ unmarked skill blocks only shrank relative to $MODE_OR_BASE_REF"
