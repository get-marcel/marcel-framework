#!/usr/bin/env bash
# Prints what is wrong with the caller's Java, and fails, when it cannot build.
set -euo pipefail
MINIMUM=25

if ! command -v java >/dev/null; then
  PROBLEM="it is not installed."
elif ! OUTPUT="$(java -XshowSettings:properties -version 2>&1)"; then
  PROBLEM="java does not run:"$'\n'"$OUTPUT"
else
  VERSION="$(sed -n 's/^ *java\.specification\.version = //p' <<<"$OUTPUT")"
  case "${VERSION%%.*}" in
    "" | *[!0-9]*) PROBLEM="java does not say its version:"$'\n'"$OUTPUT" ;;
    *)
      [ "${VERSION%%.*}" -lt "$MINIMUM" ] || exit 0
      PROBLEM="yours is Java $VERSION." ;;
  esac
fi
echo "Marcel needs Java $MINIMUM or newer, and $PROBLEM" >&2
echo "Install a current JDK, for example from https://adoptium.net/temurin/releases" >&2
exit 1
