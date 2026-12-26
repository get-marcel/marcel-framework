#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

BUNDLE="../../jvm/resources/marcel-ui/runtime.js"
OUTPUT="$BUNDLE"
if [[ "${1:-}" == --check ]]; then
  OUTPUT="$(mktemp)"
  trap 'rm -f "$OUTPUT"' EXIT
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
  --outfile="$OUTPUT"
if [[ "$OUTPUT" != "$BUNDLE" ]]; then
  cmp "$BUNDLE" "$OUTPUT" || {
    echo 'UI runtime is stale; run npm run build in framework/vendor/ui-runtime' >&2
    exit 1
  }
fi
