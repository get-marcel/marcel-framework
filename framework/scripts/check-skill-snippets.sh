#!/usr/bin/env bash
# Compiles marked skill and Coder-guide blocks; portable bash 3.2 (macOS).
set -euo pipefail
cd "$(dirname "$0")/../.."   # repo root

HERE="framework/scripts/.skill-snippets"
PREAMBLE="$HERE/preamble.scala"
JS_PREAMBLE="$HERE/preambleJs.scala"
GUIDE="framework/APP-CODER-AGENTS.md"
GUIDE_PREAMBLE="$HERE/preambleAppCoder.scala"
# Skill documents that share the guide's running app instead of the skills' own.
GUIDE_SKILL_DOCUMENTS="$HERE/guide-skill-documents.txt"
GUIDE_SOURCES="$GUIDE and the documents of $GUIDE_SKILL_DOCUMENTS"
SKILLS_DIR="framework/.skeleton/.agents/skills"
SKELETON_TEST_PROJECT="framework/.skeleton/test/project.scala"
SKELETON_RUNTIME_USERS="framework/.skeleton/test/RuntimeUsers.scala"
SPLITTER="framework/scripts/skill-blocks.sh"
COMPOSER="framework/scripts/compose-skill-snippets.sh"
SKELETON_SHARED="framework/.skeleton/shared"

for required_path in "$PREAMBLE" "$JS_PREAMBLE" "$GUIDE" "$GUIDE_PREAMBLE" "$GUIDE_SKILL_DOCUMENTS" "$SPLITTER" "$COMPOSER" "$SKILLS_DIR" \
         "$SKELETON_TEST_PROJECT" "$SKELETON_RUNTIME_USERS" "$SKELETON_SHARED"; do
  if [ ! -e "$required_path" ]; then
    echo "ERROR: expected path not found: $required_path (did the framework layout move? update this script)" >&2
    exit 1
  fi
done

dependencies_of() { sed -n 's|^//> *using dep  *"\([^"]*\)".*|\1|p' "$1"; }

JVM_DEP_ARGS=()
while IFS= read -r coord; do
  [ -n "$coord" ] && JVM_DEP_ARGS+=(--dep "$coord")
done < <(dependencies_of "$SKELETON_TEST_PROJECT")
if [ "${#JVM_DEP_ARGS[@]}" -eq 0 ]; then
  echo "ERROR: parsed no test-scope deps from $SKELETON_TEST_PROJECT" >&2
  echo "       (did the '//> using dep' directive format change? update the sed here)" >&2
  exit 1
fi
SNIPPET_COMPILE_ARGS=(
  --suppress-directives-in-multiple-files-warning --server=false
)

log() { echo "[check-skill-snippets] $*"; }

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# Both fixtures define app.Schema and app.AppMain, so the guide compiles apart.
SKILL_DOCS="$WORK/skill-docs"
GUIDE_DOCS="$WORK/guide-docs"
mkdir -p "$GUIDE_DOCS/framework"
cp -R "$SKILLS_DIR" "$SKILL_DOCS"
cp "$GUIDE" "$GUIDE_DOCS/framework/"
while IFS= read -r document; do
  mkdir -p "$(dirname "$GUIDE_DOCS/$document")"
  mv "$SKILL_DOCS/$document" "$GUIDE_DOCS/$document"
done < "$GUIDE_SKILL_DOCUMENTS"

BLOCKS="$WORK/blocks"
bash "$SPLITTER" split "$SKILL_DOCS" "$BLOCKS"
MANIFEST="$BLOCKS/blocks.tsv"

GUIDE_BLOCKS="$WORK/guide-blocks"
: > "$WORK/no-unmarked-blocks.txt"
log "every scala block in $GUIDE_SOURCES compiles (its fixture: $GUIDE_PREAMBLE)"
if ! bash "$SPLITTER" check "$GUIDE_DOCS" "$WORK/no-unmarked-blocks.txt" ||
    grep -rq '<!-- compile-check-skip' "$GUIDE_DOCS"; then
  echo "ERROR: mark every scala block of $GUIDE_SOURCES '<!-- compile-check -->' and give" >&2
  echo "       it what it needs in $GUIDE_PREAMBLE. An anti-example goes in a" >&2
  echo "       'text' fence; these documents take no compile-check-skip markers." >&2
  exit 1
fi
bash "$SPLITTER" split "$GUIDE_DOCS" "$GUIDE_BLOCKS"
if awk -F'\t' '$2 != "jvm" { found = 1 } END { exit !found }' "$GUIDE_BLOCKS/blocks.tsv"; then
  echo "ERROR: $GUIDE_SOURCES take '<!-- compile-check -->' blocks only; their fixture is JVM." >&2
  exit 1
fi

source framework/scripts/use-framework-repository.sh
VERSION_KIND="$(framework_version_kind)"
use_framework_repository "$VERSION_KIND" "$WORK"
APP_PROJECT="$WORK/app-project"
bash framework/scripts/framework-version.sh render "$VERSION_KIND" "$APP_PROJECT"

# A later -Wconf overrides the earlier any:error; fragments import unused names.
printf '\n%s\n' '//> using options "-Wconf:src=.*/(fixture|fragments)/.*&id=E198:s"' >> "$APP_PROJECT/project.scala"

JVM_WORK="$WORK/jvm-snippets"
JS_WORK="$WORK/js-snippets"
mkdir -p "$JVM_WORK"/{fixture,fragments,files} "$JS_WORK"/{fixture,fragments,files}
bash "$COMPOSER" "$BLOCKS" "$JVM_WORK" "$JS_WORK"

block_count_of() {
  awk -F'\t' -v platform="$1" '$2 == platform { count++ } END { print count + 0 }' "$MANIFEST"
}
jvm_blocks="$(block_count_of jvm)"
js_blocks="$(block_count_of js)"

coverage_of() {
  awk -F'\t' -v platform="$1" '$2 == platform { count[$1]++ } END { for (skill in count) print skill "(" count[skill] ")" }' "$MANIFEST" |
    LC_ALL=C sort | tr '\n' ' '
}
covered="$(coverage_of jvm)"
js_covered="$(coverage_of js)"

if [ "$jvm_blocks" -eq 0 ]; then
  echo "ERROR: no '<!-- compile-check -->' blocks found under $SKILLS_DIR." >&2
  echo "       Either the marker convention was dropped or the layout moved — refusing to pass vacuously." >&2
  exit 1
fi
if [ "$js_blocks" -eq 0 ]; then
  echo "ERROR: no '<!-- compile-check-js -->' blocks found under $SKILLS_DIR." >&2
  echo "       Refusing to let Scala.js guidance coverage pass vacuously." >&2
  exit 1
fi

cp "$JS_PREAMBLE" "$JS_WORK/fixture/preambleJs.scala"
log "compiling $js_blocks Scala.js marked block(s) +fixture: ${js_covered}"
if scala-cli --power compile "$JS_WORK" "$SKELETON_SHARED" \
    "$APP_PROJECT/project.scala" "$APP_PROJECT/js/project.scala" \
    --platform scala-js "${SNIPPET_COMPILE_ARGS[@]}"; then
  echo "✓ all $js_blocks compile-checked Scala.js skill snippet(s) compile"
else
  echo "ERROR: a compile-check-js skill snippet no longer compiles." >&2
  exit 1
fi

compile_jvm() {
  scala-cli --power compile "$1" \
    "$APP_PROJECT/project.scala" "$APP_PROJECT/jvm/project.scala" \
    "${JVM_DEP_ARGS[@]}" --platform jvm "${SNIPPET_COMPILE_ARGS[@]}"
}

log "compiling $jvm_blocks marked block(s) +fixture against the framework: ${covered}"

cp "$PREAMBLE" "$JVM_WORK/fixture/preamble.scala"
grep -v '^//> using' "$SKELETON_RUNTIME_USERS" > "$JVM_WORK/files/RuntimeUsers.scala"

if compile_jvm "$JVM_WORK"; then
  echo "✓ all $jvm_blocks compile-checked skill snippet(s) compile against the current framework"
else
  echo >&2
  echo "ERROR: a compile-checked skill snippet no longer compiles against the framework." >&2
  echo "       A framework signature changed and a SKILL.md snippet was not updated (or the" >&2
  echo "       fixture in $PREAMBLE needs the same update). Fix the DOC to match the code —" >&2
  echo "       that is the whole point of this guard: the skill must not lie to the agent." >&2
  exit 1
fi

GUIDE_WORK="$WORK/guide-snippets"
mkdir -p "$GUIDE_WORK"/{fixture,fragments,files} "$WORK/guide-js-unused"
bash "$COMPOSER" "$GUIDE_BLOCKS" "$GUIDE_WORK" "$WORK/guide-js-unused"
cp "$GUIDE_PREAMBLE" "$GUIDE_WORK/fixture/"
guide_blocks="$(awk 'END { print NR }' "$GUIDE_BLOCKS/blocks.tsv")"
log "compiling $guide_blocks marked block(s) of $GUIDE_SOURCES +fixture against the framework"
if compile_jvm "$GUIDE_WORK"; then
  echo "✓ all $guide_blocks compile-checked block(s) of $GUIDE_SOURCES compile against the current framework"
else
  echo "ERROR: a compile-checked block of $GUIDE_SOURCES no longer compiles against the framework." >&2
  echo "       Fix the document to match the code, or $GUIDE_PREAMBLE when the running example needs it." >&2
  exit 1
fi
