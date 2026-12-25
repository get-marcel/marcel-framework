#!/usr/bin/env bash
# `scala-cli fmt --scalafmt-launcher` target that runs scalafmt on the JVM.
# Native scalafmt can deadlock in its GC on macOS (scala-native#5051).
# The CLI loads the scalafmt version named by .scalafmt.conf.
set -euo pipefail

exec scala-cli run --server=false --suppress-outdated-dependency-warning \
  --dep org.scalameta:scalafmt-cli_2.13:3.9.1 \
  --main-class org.scalafmt.cli.Cli -- "$@"
