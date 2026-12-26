#!/usr/bin/env bash
set -euo pipefail
step() { echo; echo "=== $(date -u +%T) $*"; }
cd "$HOME"; ls -A; command -v scala-cli; scala-cli version
tar -xzf marcel-sdk-*.tar.gz
export PATH="$PATH:$HOME/marcel-sdk"
step new
marcel new ~/my-app
cd ~/my-app
ls -A; cat AGENTS.md CLAUDE.md
step "write the shopping list app over the blank one"
cp -R /in/app/. .
cp ~/marcel-sdk/framework/.skeleton/web/i18n/pt-BR.json web/i18n/
step "translate, as the i18n skill says"
export COURSIER_REPOSITORIES="ivy2Local|central|file://$HOME/marcel-sdk/sdk/maven"
mkdir -p data
scala-cli --power package project.scala shared jvm --platform jvm \
  --main-class marcel.server.AppRunner --assembly --preamble=false -o data/app.jar -f
marcel i18n translate --jar data/app.jar
ls -l web/i18n
step "tests, as the tests skill says"
scala-cli --power test . --platform jvm
unset COURSIER_REPOSITORIES
step build
time marcel build --image my-app
