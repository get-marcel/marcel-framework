#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

RESOURCES="../../jvm/resources/marcel-ui"
SAMPLES="../../test/resources/class-merge-samples.json"
OUTPUT="$(mktemp -d)"
trap 'rm -rf "$OUTPUT"' EXIT
IS_CHECK=false
if [[ "${1:-}" == --check ]]; then
  IS_CHECK=true
elif [[ $# -ne 0 ]]; then
  echo 'usage: build.sh [--check]' >&2
  exit 2
fi

THEME="$(node -e '
const { theme } = require("../../.skeleton/tailwind.config.js");
process.stdout.write(JSON.stringify({
  fontSize: Object.keys(theme.extend.fontSize),
  boxShadow: Object.keys(theme.extend.boxShadow),
}));
')"

NOTICE="/*! tailwind-merge
$(cat tailwind-merge-LICENSE.md)

clsx, used through tailwind-merge
$(cat clsx-LICENSE.md)
*/"
node_modules/.bin/esbuild index.ts --define:frameworkTheme="$THEME" --bundle --minify --format=iife \
  --global-name=MarcelTailwindMerge \
  --footer:js='globalThis.MarcelTailwindMerge = MarcelTailwindMerge;' \
  --banner:js="$NOTICE" \
  --outfile="$OUTPUT/runtime.js"
node --experimental-strip-types class-groups.mts "$THEME" "$OUTPUT/class-groups.json" "$OUTPUT/samples.json"

install_or_compare() {
  if [[ "$IS_CHECK" == false ]]; then
    cp "$1" "$2"
  elif ! cmp "$2" "$1"; then
    echo "$2 is stale; run npm run build in framework/vendor/ui-runtime" >&2
    exit 1
  fi
}
install_or_compare "$OUTPUT/runtime.js" "$RESOURCES/runtime.js"
install_or_compare "$OUTPUT/class-groups.json" "$RESOURCES/class-groups.json"
install_or_compare "$OUTPUT/samples.json" "$SAMPLES"
