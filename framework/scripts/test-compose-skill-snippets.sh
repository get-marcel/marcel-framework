#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

SKILLS="$WORK/skills"
BLOCKS="$WORK/blocks"
JVM_OUT="$WORK/jvm"
JS_OUT="$WORK/js"
COMPOSE="$ROOT/framework/scripts/compose-skill-snippets.sh"
mkdir -p "$SKILLS/demo-skill" "$JVM_OUT"/{fragments,files} "$JS_OUT"/{fragments,files}

cat > "$SKILLS/demo-skill/SKILL.md" <<'SKILL_END'
# demo

<!-- compile-check -->
```scala
//> using dep "x"
package demo
import marcel.core.*
val jvmBlock = 1
```

<!-- compile-check-js -->
```scala
val jsBlock = 2
```

<!-- compile-check -->
```scala
//> using dep "y"
```

```scala
val grandfathered = 3
```
SKILL_END

bash "$ROOT/framework/scripts/skill-blocks.sh" split "$SKILLS" "$BLOCKS"
bash "$COMPOSE" "$BLOCKS" "$JVM_OUT" "$JS_OUT"

expect_composed() {
  local file="$1" expected="$2"
  if [ "$(cat "$file")" != "$expected" ]; then
    echo "FAIL: $file is not the expected composition" >&2
    cat "$file" >&2
    exit 1
  fi
  echo "ok: $(basename "$file")"
}

jvm_header='package app
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.values.*
import marcel.boot.*
import marcel.effects.*
import marcel.events.*
import marcel.handlers.*
import marcel.jobs.*
import marcel.webhooks.*
import java.time.{LocalDate, LocalDateTime, LocalTime, Instant, Duration, Period}
import io.circe.Json'

expect_composed "$JVM_OUT/files/demo_skill_1_jvm.scala" 'package demo
import marcel.core.*
val jvmBlock = 1'
expect_composed "$JS_OUT/fragments/demo_skill_2_js.scala" 'package app
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.routes.*
import marcel.rules.*
import marcel.values.*
import marcel.page.*
import marcel.ui.*
import tyrian.*
import tyrian.Html.*

val jsBlock = 2'
expect_composed "$JVM_OUT/fragments/demo_skill_3_jvm.scala" "$jvm_header"

composed_count="$(find "$JVM_OUT" "$JS_OUT" -type f | wc -l | tr -d ' ')"
if [ "$composed_count" != 3 ]; then
  echo "FAIL: expected 3 composed files, found $composed_count" >&2
  exit 1
fi
echo "ok: only compile-checked blocks are composed"

expect_failure() {
  local case_name="$1" expected_message="$2" output
  if output="$(bash "$COMPOSE" "$BLOCKS" "$JVM_OUT" "$JS_OUT" 2>&1)"; then
    echo "FAIL: $case_name should fail" >&2
    exit 1
  fi
  if ! printf '%s' "$output" | grep -qF -- "$expected_message"; then
    echo "FAIL: $case_name did not report: $expected_message" >&2
    printf '%s\n' "$output" >&2
    exit 1
  fi
  echo "ok: $case_name"
}

printf 'demo\tnative\tfile\t%s\n' "$BLOCKS/demo_1_jvm.scala" > "$BLOCKS/blocks.tsv"
expect_failure unknown-platform "unknown platform 'native'"

printf 'demo\tjvm\tfile\t%s\n' "$BLOCKS/missing.scala" > "$BLOCKS/blocks.tsv"
expect_failure unreadable-block "missing.scala"

echo "all cases passed"
