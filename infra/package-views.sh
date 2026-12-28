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
CLASSPATH="$(bash "$(dirname "$0")/compile-views.sh" "$WS" "$JAR" "$SCRATCH/views" "$SCRATCH/classes")"

java -cp "$JAR" marcel.server.ViewsPackager "$JAR" "$SCRATCH/classes" "$CLASSPATH" "$SCRATCH/app.jar"
mv -f "$SCRATCH/app.jar" "$JAR"
