#!/usr/bin/env bash
set -euo pipefail
SCRIPTS_DIR="$(cd "$(dirname "$0")" && pwd)"

[ "$#" -eq 1 ] || { echo "usage: check-app-project-resolution.sh --release|--dev" >&2; exit 2; }
kind="$1"
version="$(bash "$SCRIPTS_DIR/framework-version.sh" print "$kind")"
workspace="$(mktemp -d)"
trap 'rm -rf "$workspace"' EXIT

bash "$SCRIPTS_DIR/framework-version.sh" render "$kind" "$workspace"
mkdir -p "$workspace/shared" "$workspace/jvm" "$workspace/js"
cat > "$workspace/shared/Probe.scala" <<'SCALA'
package probe

object Probe:
  val label: marcel.values.NonEmptyString = marcel.values.NonEmptyString.unsafe("probe")
SCALA
cat > "$workspace/jvm/Main.scala" <<'SCALA'
package probe

@main def linkedFrameworkVersion(): Unit =
  val frameworkLoader = marcel.server.FrameworkVersion.getClass.getClassLoader
  val linked = marcel.server.FrameworkVersion.readEmbedded(frameworkLoader)
  val catsEffect = classOf[cats.effect.unsafe.IORuntime].getPackage.getImplementationVersion
  println(s"${linked.map(_.text).getOrElse("none")} $catsEffect")
SCALA
cat > "$workspace/js/Page.scala" <<'SCALA'
package probe

import tyrian.Html

object Page:
  val view: Html[Nothing] = Html.div(Html.text(Probe.label.toString))
SCALA

cd "$workspace"
heap="--bloop-java-opt=-Xmx${MARCEL_BLOOP_HEAP:-3g}"
linked="$(scala-cli --power run project.scala shared jvm --platform jvm "$heap" \
  --main-class probe.linkedFrameworkVersion)"
expected="$version 3.7.1.1-marcel"
[ "$linked" = "$expected" ] || { echo "jvm linked '$linked', expected '$expected'" >&2; exit 1; }
js_classpath="$(scala-cli --power compile project.scala shared js --platform scala-js "$heap" \
  --print-class-path)"
snabbdom="$(tr ':' '\n' <<< "$js_classpath" | grep 'scala-js-snabbdom' || true)"
[ -n "$snabbdom" ] && [ "$(wc -l <<< "$snabbdom")" -eq 1 ] \
  && grep -Eq 'io[./]github[./]felipehummel' <<< "$snabbdom" \
  || { echo "scala-js must link only the vendored snabbdom fork, got: ${snabbdom:-none}" >&2; exit 1; }
echo "scala-js links snabbdom $snabbdom"
echo "app project resolves framework $version on jvm and scala-js"
