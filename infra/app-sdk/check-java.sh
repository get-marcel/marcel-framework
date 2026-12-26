#!/usr/bin/env bash
# Prints what is wrong with the caller's Java, and fails, when it cannot build.
set -euo pipefail
MINIMUM=21

# macOS has a java command that only reports that Java is not installed.
if ! SETTINGS="$(java -XshowSettings:properties -version 2>&1)"; then
  echo "Marcel needs Java $MINIMUM or newer, and it is not installed." >&2
else
  VERSION="$(sed -n 's/^ *java\.specification\.version = //p' <<<"$SETTINGS")"
  [ "${VERSION%%.*}" -lt "$MINIMUM" ] || exit 0
  echo "Marcel needs Java $MINIMUM or newer, and yours is Java $VERSION." >&2
fi
echo "Install a current JDK, for example from https://adoptium.net/temurin/releases" >&2
exit 1
