# Sourced by the browser checks in this directory.

chrome_path() {
  if [ -n "${CHROME_BIN:-}" ]; then
    echo "$CHROME_BIN"
  elif [ -x "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" ]; then
    echo "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
  elif ! command -v google-chrome && ! command -v chromium; then
    echo "Set CHROME_BIN to a Chrome or Chromium executable." >&2
    return 1
  fi
}

# Writes each <name>.ts as <name>.js in the output directory.
strip_types() {
  node --input-type=module -e '
import { readFileSync, writeFileSync } from "node:fs";
import { stripTypeScriptTypes } from "node:module";
import { basename, join } from "node:path";
const [outputDir, ...sources] = process.argv.slice(1);
for (const source of sources) {
  const target = join(outputDir, `${basename(source, ".ts")}.js`);
  writeFileSync(target, stripTypeScriptTypes(readFileSync(source, "utf8")));
}
' "$@"
}
