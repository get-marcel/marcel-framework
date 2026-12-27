#!/usr/bin/env bash
# Compiles an app's views for the JVM and adds them to its server jar.
set -euo pipefail
WS="${1:?usage: package-views.sh <workspace dir> <app jar>}"
JAR="${2:?usage: package-views.sh <workspace dir> <app jar>}"
WS="$(cd "$WS" && pwd)"
JAR="$(cd "$(dirname "$JAR")" && pwd)/$(basename "$JAR")"

SCRATCH="$(mktemp -d)"
trap 'rm -rf "$SCRATCH"' EXIT
VIEWS="$SCRATCH/views"
mkdir -p "$VIEWS"

VERSION="$(unzip -p "$JAR" marcel/framework-version.txt)"
grep -E '^//> using (scala|jvm) ' "$WS/project.scala" > "$VIEWS/project.scala"
cat >> "$VIEWS/project.scala" <<PROJECT
//> using platform jvm
//> using dep "dev.marcel::marcel-framework-views:$VERSION"
//> using options "-java-output-version:25" "-Yimports:java.lang,scala,scala.Predef,marcel.views.BrowserImports" "-nowarn"
PROJECT

# The directive hides a file from the JVM; a blank line keeps line numbers.
while IFS= read -r source; do
  mkdir -p "$VIEWS/$(dirname "$source")"
  sed -E 's|^//> using target\..*$||' "$WS/$source" > "$VIEWS/$source"
done < <(cd "$WS" && find js -name '*.scala' -type f)

CLASSPATH="$(cd "$VIEWS" && scala-cli compile . "--bloop-java-opt=-Xmx${MARCEL_BUILD_HEAP:-4g}" \
  --extra-jars "$JAR" --destination "$SCRATCH/classes" --print-class-path \
  --suppress-directives-in-multiple-files-warning | tail -n 1)"

java -cp "$JAR" marcel.server.ViewsPackager "$JAR" "$SCRATCH/classes" "$CLASSPATH" "$SCRATCH/app.jar"
mv -f "$SCRATCH/app.jar" "$JAR"
