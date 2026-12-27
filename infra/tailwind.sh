#!/usr/bin/env bash
# Runs the pinned Tailwind, and downloads it on first use.
set -euo pipefail

VERSION="v3.4.19"
case "$(uname -s):$(uname -m)" in
  Linux:x86_64 | Linux:amd64)  ASSET="tailwindcss-linux-x64" ;;
  Linux:aarch64 | Linux:arm64) ASSET="tailwindcss-linux-arm64" ;;
  Darwin:arm64)                ASSET="tailwindcss-macos-arm64" ;;
  Darwin:x86_64)               ASSET="tailwindcss-macos-x64" ;;
  *) echo "no Tailwind binary mapping for $(uname -s):$(uname -m)" >&2; exit 1 ;;
esac

BINARY="${MARCEL_HOME:-$HOME/.marcel}/bin/tailwindcss-$VERSION-$ASSET"
if [ ! -x "$BINARY" ]; then
  mkdir -p "$(dirname "$BINARY")"
  echo "downloading Tailwind $VERSION ($ASSET)" >&2
  # Several commands may start at once, so the binary appears complete.
  DOWNLOAD="$(mktemp "$BINARY.XXXXXX")"
  trap 'rm -f "$DOWNLOAD"' EXIT
  curl -fsSL "https://github.com/tailwindlabs/tailwindcss/releases/download/$VERSION/$ASSET" -o "$DOWNLOAD"
  chmod +x "$DOWNLOAD"
  mv -f "$DOWNLOAD" "$BINARY"
  trap - EXIT
fi
exec "$BINARY" "$@"
