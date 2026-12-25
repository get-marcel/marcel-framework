#!/usr/bin/env bash
set -euo pipefail

if [ $# -ne 3 ]; then
  echo "usage: $0 <blocks-dir> <jvm-work-dir> <js-work-dir>" >&2
  exit 2
fi
BLOCKS="$1"
JVM_WORK="$2"
JS_WORK="$3"

compose() {
  local block="$1" work_dir="$2" platform="$3" shape="$4"
  local name
  name="$(basename "$block")"
  name="${name//-/_}"
  if [ "$shape" = "file" ]; then
    grep -v '^//> using' "$block" > "$work_dir/files/$name" || [ $? -eq 1 ]
  else
    {
      echo "package app"
      for package in async codec core entity evolution forms policy read routes rules values; do
        echo "import marcel.$package.*"
      done
      if [ "$platform" = "js" ]; then
        echo "import marcel.page.*"
        echo "import marcel.ui.*"
        echo "import tyrian.*"
        echo "import tyrian.Html.*"
      else
        for package in boot effects events handlers jobs webhooks; do
          echo "import marcel.$package.*"
        done
        echo "import java.time.{LocalDate, LocalDateTime, LocalTime, Instant, Duration, Period}"
        echo "import io.circe.Json"
      fi
      echo
      grep -v '^//> using' "$block" || [ $? -eq 1 ]
    } > "$work_dir/fragments/$name"
  fi
}

while IFS=$'\t' read -r _skill platform shape block; do
  case "$platform" in
    jvm) compose "$block" "$JVM_WORK" jvm "$shape" ;;
    js) compose "$block" "$JS_WORK" js "$shape" ;;
    *) echo "ERROR: unknown platform '$platform' in $BLOCKS/blocks.tsv" >&2; exit 1 ;;
  esac
done < "$BLOCKS/blocks.tsv"
