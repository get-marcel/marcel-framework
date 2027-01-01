#!/usr/bin/env bash
# Rebuilds the jars and pom in ../maven. Edit the ivy.xml in ../ivy by hand.
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
VENDOR="$(dirname "$HERE")"
CENTRAL="${MAVEN_CENTRAL:-https://repo1.maven.org/maven2}"
UPSTREAM=3.7.1
VERSION=3.7.1.1-marcel
SCALA=3.3.4
MODULE=cats-effect_3
SOURCE=cats/effect/unsafe/WorkStealingThreadPool
CONSTANTS=cats/effect/unsafe/WorkStealingThreadPoolConstants.java

[[ "$(java --version)" =~ ^[a-z]+\ 25[.\ ] ]] || { echo "build.sh needs JDK 25" >&2; exit 1; }

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
cd "$WORK"

# fetch <directory> <group path> <artifact> <version> [suffix]
fetch() {
  mkdir -p "$1"
  curl -fsSL --retry 5 --retry-all-errors -o "$1/$3-$4${5:-.jar}" "$CENTRAL/$2/$3/$4/$3-$4${5:-.jar}"
}

fetch upstream org/typelevel "$MODULE" "$UPSTREAM"
fetch upstream org/typelevel "$MODULE" "$UPSTREAM" -sources.jar
fetch upstream org/typelevel "$MODULE" "$UPSTREAM" .pom
sha256sum -c --quiet "$HERE/upstream.sha256"

fetch compiler org/scala-lang scala3-compiler_3 "$SCALA"
fetch compiler org/scala-lang scala3-interfaces "$SCALA"
fetch compiler org/scala-lang tasty-core_3 "$SCALA"
fetch compiler org/scala-lang/modules scala-asm 9.7.0-scala-2
fetch compiler org/scala-sbt compiler-interface 1.9.6
fetch compiler org/scala-sbt util-interface 1.9.8
fetch libraries org/scala-lang scala3-library_3 "$SCALA"
fetch libraries org/scala-lang scala-library 2.13.14
fetch libraries org/typelevel cats-core_3 2.13.0
fetch libraries org/typelevel cats-kernel_3 2.13.0
fetch libraries org/typelevel cats-effect-kernel_3 "$UPSTREAM"
fetch libraries org/typelevel cats-effect-std_3 "$UPSTREAM"
fetch libraries org/typelevel scalac-compat-annotation_3 0.1.4

compile() {
  mkdir -p "$2"
  (cd "$1" && java -Xss8m -cp "$WORK/compiler/*:$WORK/libraries/*" dotty.tools.dotc.Main \
    -java-output-version:8 -Ykind-projector -d "$WORK/$2" \
    -classpath "$WORK/upstream/$MODULE-$UPSTREAM.jar:$(printf '%s:' "$WORK"/libraries/*.jar)" \
    "$SOURCE.scala" "$CONSTANTS")
}

mkdir classes sources
unzip -q "upstream/$MODULE-$UPSTREAM.jar" -d classes
unzip -q "upstream/$MODULE-$UPSTREAM-sources.jar" -d sources

# A wrong compiler fails here: it must rebuild the published bytecode.
compile sources unpatched
bytecode() { (cd "$1" && javap -p -c -constants "$SOURCE"*.class | grep -v '^Compiled from'); }
bytecode unpatched > unpatched.txt
(cd unpatched && find . -name '*.class') | while IFS= read -r file; do
  mkdir -p "published/$(dirname "$file")"
  cp "classes/$file" "published/$file"
done
bytecode published > published.txt
diff unpatched.txt published.txt

patch -s -p1 -d sources < "$HERE/publish-before-unpark.patch"
compile sources patched
cp -R patched/. classes/

jar_directory() {
  # Every build must give the same bytes: fix the creator, time and order.
  { echo "Created-By: marcel-framework"
    sed "s/^\(Implementation\|Specification\)-Version: .*/\1-Version: $VERSION/" "$1/META-INF/MANIFEST.MF"
  } > "$WORK/manifest"
  (cd "$1" && find . -type f ! -path ./META-INF/MANIFEST.MF | sed 's|^\./||' | LC_ALL=C sort > "$WORK/entries"
    jar --create --file "$2" --date=2010-01-01T00:00:00Z --manifest "$WORK/manifest" "@$WORK/entries")
}

MAVEN="$VENDOR/maven/org/typelevel/$MODULE/$VERSION"
rm -rf "$MAVEN"
mkdir -p "$MAVEN"
jar_directory classes "$MAVEN/$MODULE-$VERSION.jar"
jar_directory sources "$MAVEN/$MODULE-$VERSION-sources.jar"
# The first version in the pom is its own; the others name unpatched modules.
awk -v version="$VERSION" '!isDone && /<version>/ { sub(/>[^<]*</, ">" version "<"); isDone = 1 } { print }' \
  "upstream/$MODULE-$UPSTREAM.pom" > "$MAVEN/$MODULE-$VERSION.pom"
echo "built $MODULE $VERSION"
