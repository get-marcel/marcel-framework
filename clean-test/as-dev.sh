#!/usr/bin/env bash
set -euo pipefail
step() { echo; echo "=== $(date -u +%T) $*"; }
cd "$HOME"; ls -A; command -v scala-cli; scala-cli version
tar -xzf marcel-sdk-*.tar.gz
export PATH="$PATH:$HOME/marcel-sdk"
step new
marcel new ~/my-app
cd ~/my-app
step build
time marcel build --image my-app
step run
docker run -d --name my-app -p 8080:8080 -v my-app:/data \
  -e MARCEL_APP_NAME=my-app -e MARCEL_APP_PUBLIC_URL=http://localhost:8080/ \
  -e MARCEL_AUTH_SECRET="$(openssl rand -base64 32)" my-app
curl -fsS --retry 30 --retry-delay 1 --retry-all-errors -o /dev/null -w 'home %{http_code}\n' http://localhost:8080/
docker logs my-app 2>&1 | tail -20
