#!/usr/bin/env bash
# Adds an app's views to its server jar. Exit code 3: they do not compile.
set -euo pipefail
WS="${1:?usage: package-views.sh <workspace dir> <app jar>}"
JAR="${2:?usage: package-views.sh <workspace dir> <app jar>}"
WS="$(cd "$WS" && pwd)"
JAR="$(cd "$(dirname "$JAR")" && pwd)/$(basename "$JAR")"

DESCRIBES_PAGES="$(java -cp "$JAR" marcel.server.DescribedPagesPrinter)"
if [ "$DESCRIBES_PAGES" = false ]; then
  echo "package-views: the app describes no public page"
  exit 0
fi

SCRATCH="$(mktemp -d)"
trap 'rm -rf "$SCRATCH"' EXIT
VIEWS="$SCRATCH/views"
mkdir -p "$VIEWS"

JAVA_OUTPUT="$(grep -o '"-java-output-version:[^"]*"' "$WS/project.scala")"
{
  grep -E '^//> using (scala|jvm) ' "$WS/project.scala"
  grep '^//> using dep "dev.marcel::marcel-framework::' "$WS/jvm/project.scala" \
    | sed 's|::marcel-framework::|::marcel-framework-views:|'
  echo '//> using platform jvm'
  echo "//> using options $JAVA_OUTPUT \"-Yimports:java.lang,scala,scala.Predef,marcel.views.BrowserImports\" \"-nowarn\""
} > "$VIEWS/project.scala"

# The directive hides a file from the JVM; a blank line keeps line numbers.
while IFS= read -r source; do
  mkdir -p "$VIEWS/$(dirname "$source")"
  sed -E 's|^//> using target\..*$||' "$WS/$source" > "$VIEWS/$source"
done < <(cd "$WS" && find js -name '*.scala' -type f)

CLASSPATH="$(cd "$VIEWS" && scala-cli compile . "--bloop-java-opt=-Xmx${MARCEL_BUILD_HEAP:-4g}" \
  --extra-jars "$JAR" --destination "$SCRATCH/classes" --print-class-path \
  --suppress-directives-in-multiple-files-warning | tail -n 1)" || exit 3

java -cp "$JAR" marcel.server.ViewsPackager "$JAR" "$SCRATCH/classes" "$CLASSPATH" "$SCRATCH/app.jar"
mv -f "$SCRATCH/app.jar" "$JAR"
