#!/usr/bin/env bash
# Prints the views' class path. Exit code 3: they do not compile.
set -euo pipefail
USAGE="usage: compile-views.sh <workspace dir> <server class path> <sources dir> <classes dir>"
WS="$(cd "${1:?$USAGE}" && pwd)"
SERVER="${2:?$USAGE}"
SOURCES="${3:?$USAGE}"
CLASSES="${4:?$USAGE}"

# scala-cli keeps its incremental state beside the sources.
mkdir -p "$SOURCES"
rm -rf "$SOURCES/js" "$CLASSES"

OPTIONS="$(grep -oE '"-(java-output-version|Xmax-inlines):[^"]*"' "$WS/project.scala" | tr '\n' ' ')"
{
  grep -E '^//> using (scala|jvm) ' "$WS/project.scala"
  grep '^//> using dep "dev.marcel::marcel-framework::' "$WS/jvm/project.scala" \
    | sed 's|::marcel-framework::|::marcel-framework-views:|'
  echo '//> using platform jvm'
  echo "//> using options $OPTIONS\"-Yimports:java.lang,scala,scala.Predef,marcel.views.BrowserImports\" \"-nowarn\""
} > "$SOURCES/project.scala"

# The directive hides a file from the JVM; a blank line keeps line numbers.
while IFS= read -r source; do
  mkdir -p "$SOURCES/$(dirname "$source")"
  sed -E 's|^//> using target\..*$||' "$WS/$source" > "$SOURCES/$source"
done < <(cd "$WS" && find js -name '*.scala' -type f)

cd "$SOURCES"
scala-cli compile . "--bloop-java-opt=-Xmx${MARCEL_BUILD_HEAP:-4g}" \
  --extra-jars "$SERVER" --destination "$CLASSES" --print-class-path \
  --suppress-directives-in-multiple-files-warning | tail -n 1 || exit 3
