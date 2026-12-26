#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."  # repo root
REPO="$(pwd)"

die() { echo "build-app: $*" >&2; exit 1; }
log() { echo "[build-app] $*"; }

WS="${1:-}"
OUT="${2:-}"
[ -n "$WS" ] && [ -n "$OUT" ] || die "usage: build-app.sh <workspace-dir> <outdir>"
[ -d "$WS" ] || die "no workspace at $WS"
if [[ ! -f "$WS/.studio/app-contract.json" && ! -f "$WS/.studio/use-cases.json" ]]; then
  die "$WS is missing .studio/app-contract.json"
fi

mkdir -p "$OUT"
OUT_ABS="$(cd "$OUT" && pwd)"
BLOOP_OPT="--bloop-java-opt=-Xmx${MARCEL_BUILD_HEAP:-4g}"

source framework/scripts/use-framework-repository.sh
SCRATCH="$(mktemp -d)"
trap 'rm -rf "${STAGE:-}" "$SCRATCH"' EXIT
VERSION_KIND="$(framework_version_kind)" || die "bad framework version kind"
use_framework_repository "$VERSION_KIND" "$SCRATCH" || die "no framework repository"
log "framework $(bash framework/scripts/framework-version.sh print "$VERSION_KIND")"

TW_VERSION="v3.4.19"
uname_s="$(uname -s)"; uname_m="$(uname -m)"
case "$uname_s:$uname_m" in
  Linux:x86_64|Linux:amd64)   TW_ASSET="tailwindcss-linux-x64" ;;
  Linux:aarch64|Linux:arm64)  TW_ASSET="tailwindcss-linux-arm64" ;;
  Darwin:arm64)               TW_ASSET="tailwindcss-macos-arm64" ;;
  Darwin:x86_64)              TW_ASSET="tailwindcss-macos-x64" ;;
  *) die "no Tailwind binary mapping for $uname_s:$uname_m" ;;
esac
TW_BIN="${MARCEL_HOME:-$HOME/.marcel}/bin/tailwindcss-$TW_VERSION-$TW_ASSET"
if [ ! -x "$TW_BIN" ]; then
  mkdir -p "$(dirname "$TW_BIN")"
  log "downloading Tailwind $TW_VERSION ($TW_ASSET)"
  curl -fsSL "https://github.com/tailwindlabs/tailwindcss/releases/download/$TW_VERSION/$TW_ASSET" -o "$TW_BIN"
  chmod +x "$TW_BIN"
fi

STAGE="$(mktemp -d)"
SKEL="framework/.skeleton"

[ -f "$SKEL/.scalafmt.conf" ] && cp "$SKEL/.scalafmt.conf" "$STAGE/.scalafmt.conf"
cp -R "$WS/." "$STAGE/"
rm -f "$STAGE/tailwind.config.js"
cp "$SKEL/tailwind.config.js" "$STAGE/tailwind.config.js"

# Remove a copied link; otherwise ln -s follows its stale target.
rm -rf "$STAGE/.framework-sources"
ln -s "$REPO/framework" "$STAGE/.framework-sources"

bash framework/scripts/framework-version.sh render "$VERSION_KIND" "$STAGE"

log "publish gate (marcel app verify)"
MARCEL_CONTRACT_SCHEMA="$REPO/framework/contract/app-contract.schema.json" \
  MARCEL_BLOOP_HEAP="${MARCEL_BUILD_HEAP:-4g}" \
  "$REPO/marcel" app verify --workspace "$STAGE"

log "compile (jvm)"
( cd "$STAGE" && scala-cli compile project.scala shared jvm "$BLOOP_OPT" --platform jvm )

log "test (jvm)"
( cd "$STAGE" && MARCEL_LOCALE=en scala-cli test . "$BLOOP_OPT" --platform jvm )

log "bundle js (scala-js, release)"
( cd "$STAGE" && scala-cli package project.scala shared js "$BLOOP_OPT" \
    --platform scala-js -o web/app.js -f --js-mode release )

log "bundle css (tailwind)"
( cd "$STAGE" && "$TW_BIN" -i app.css.src -o web/app.css -c tailwind.config.js )

log "package assembly jar (marcel.server.AppRunner)"
mkdir -p "$STAGE/data"
( cd "$STAGE" && scala-cli package project.scala shared jvm "$BLOOP_OPT" \
    --platform jvm --main-class marcel.server.AppRunner --assembly --preamble=false -o data/app.jar -f \
    --suppress-directives-in-multiple-files-warning )

# Validate after assembly; the copy manifest lives inside the jar.
log "i18n check (against the packaged jar)"
MARCEL_CONTRACT_SCHEMA="$REPO/framework/contract/app-contract.schema.json" \
  MARCEL_CONTRACT_TRANSLATION_SCHEMA="$REPO/framework/contract/app-contract-translation.schema.json" \
  "$REPO/marcel" i18n check --jar "$STAGE/data/app.jar" --workspace "$STAGE"

log "library notices (from the packaged jar)"
mkdir -p "$STAGE/web/assets"
unzip -p "$STAGE/data/app.jar" META-INF/marcel-framework/THIRD-PARTY-LIBRARIES.txt \
  > "$STAGE/web/assets/third-party-libraries.txt"

# Prepare the stage copy only; the workspace's index.html is user source.
log "prepare the served index (against the packaged jar)"
java -cp "$STAGE/data/app.jar" marcel.runtime.publication.PublishedIndexPreparer "$STAGE/web"

log "print the app schema (against the packaged jar)"
java -cp "$STAGE/data/app.jar" marcel.server.AppSchemaPrinter "$OUT_ABS/schema.json"

cp "$STAGE/data/app.jar" "$OUT_ABS/app.jar"
cp "$STAGE/web/app.js" "$OUT_ABS/app.js"
cp "$STAGE/web/app.css" "$OUT_ABS/app.css"
rm -rf "$OUT_ABS/web"
cp -R "$STAGE/web" "$OUT_ABS/web"
# The image runs as another user, whatever this machine's umask is.
chmod -R a+rX "$OUT_ABS/web" "$OUT_ABS/app.jar"
log "done -> $OUT_ABS (app.jar app.js app.css schema.json web/)"
ls -l "$OUT_ABS/app.jar" "$OUT_ABS/app.js" "$OUT_ABS/app.css" "$OUT_ABS/schema.json" \
  "$OUT_ABS/web/index"
