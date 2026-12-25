#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

REPO="$WORK/repo"
SKILL="framework/.skeleton/.agents/skills/demo/SKILL.md"
SIBLING="framework/.skeleton/.agents/skills/demo/references/more.md"
OTHER_SKILL="framework/.skeleton/.agents/skills/other/SKILL.md"
GENERATED_REFERENCE="framework/.skeleton/.agents/skills/ui-kit/references/label.md"
BASELINE="framework/scripts/.skill-snippets/unmarked-blocks.txt"

git_in_repo() { git -C "$REPO" -c user.name=test -c user.email=test@example.com "$@"; }

"$ROOT/scripts/sbt.sh" skillBlocks/runtimeClasspathFile >&2
MARCEL_SKILL_BLOCKS_CLASSPATH="$(cat "$ROOT/target/skillBlocks.classpath")"
export MARCEL_SKILL_BLOCKS_CLASSPATH

mkdir -p "$REPO/framework/scripts/.skill-snippets" "$(dirname "$REPO/$SKILL")"
cp "$ROOT/framework/scripts/check-unmarked-skill-blocks.sh" "$ROOT/framework/scripts/skill-blocks.sh" \
  "$REPO/framework/scripts/"

write_skill() {
  cat > "$REPO/$SKILL" <<'SKILL_END'
# demo

<!-- compile-check -->
```scala
val marked = 1
```

```scala
val grandfathered = 1
```

1. an indented one

   ```scala
   val indentedGrandfathered = 1
   ```

Some prose.
SKILL_END
}

regenerate_baseline() {
  bash "$REPO/framework/scripts/check-unmarked-skill-blocks.sh" --print > "$REPO/$BASELINE"
}

git_in_repo init -q -b main
write_skill
regenerate_baseline
git_in_repo add -A
git_in_repo commit -q -m base

expect_check() {
  local expected="$1" case_name="$2" base_ref="${3:-}" expected_message="${4:-}"
  local actual=fail output
  if output="$(cd "$REPO" && bash framework/scripts/check-unmarked-skill-blocks.sh $base_ref 2>&1)"; then
    actual=pass
  fi
  if [ "$actual" != "$expected" ]; then
    echo "FAIL: $case_name expected $expected, got $actual" >&2
    printf '%s\n' "$output" >&2
    exit 1
  fi
  if [ -n "$expected_message" ] && ! printf '%s' "$output" | grep -qF -- "$expected_message"; then
    echo "FAIL: $case_name did not report: $expected_message" >&2
    printf '%s\n' "$output" >&2
    exit 1
  fi
  echo "ok: $case_name ($expected)"
}

start_case() {
  git_in_repo checkout -q -f main
  git_in_repo clean -fdq
  git_in_repo checkout -q -B "$1"
}

add_to_skill() { printf '%s\n' "$1" >> "$REPO/$SKILL"; }

replace_in_skill() {
  sed -i.bak "s/$1/$2/" "$REPO/$SKILL" && rm "$REPO/$SKILL.bak"
}

rewrite_grandfathered_block() {
  local mode="$1" opening="${2:-}" closing="${3:-}"
  awk -v mode="$mode" -v opening="$opening" -v closing="$closing" '
    /^```scala$/ && !done { getline body
      if (body ~ /val grandfathered = 1/) {
        getline
        done = 1
        edited = (mode == "same" || mode == "delete") ? body : "val grandfathered = 2"
        if (mode == "delete") next
        if (mode == "indent") { print "    " edited; next }
        print opening
        print edited
        print closing
        next
      }
      print
      print body
      next
    }
    { print }
  ' "$REPO/$SKILL" > "$REPO/$SKILL.new" && mv "$REPO/$SKILL.new" "$REPO/$SKILL"
}

expect_check pass unchanged-skills
expect_check pass unchanged-against-base main

start_case new-unmarked-block
printf '\n```scala\nval brandNew = 1\n```\n' >> "$REPO/$SKILL"
expect_check fail new-unmarked-block-not-in-baseline "" "not compile-checked"

start_case new-unmarked-block-on-a-list-item-line
add_to_skill $'\n- ```scala\n  val onItemLine = 1\n  ```'
expect_check fail new-unmarked-block-on-a-list-item-line "" "not compile-checked"

start_case new-block-added-to-the-baseline
printf '\n```scala\nval brandNew = 1\n```\n' >> "$REPO/$SKILL"
regenerate_baseline
expect_check pass new-block-added-to-the-baseline-alone
expect_check fail new-block-added-to-the-baseline-against-base main "gained entries"

start_case edited-unmarked-block
replace_in_skill 'val grandfathered = 1' 'val grandfathered = 2'
expect_check fail edited-unmarked-block "" "not compile-checked"
regenerate_baseline
expect_check fail edited-block-with-regenerated-baseline-against-base main "gained entries"

start_case edited-indented-unmarked-block
replace_in_skill 'val indentedGrandfathered = 1' 'val indentedGrandfathered = 2'
expect_check fail edited-indented-unmarked-block "" "not compile-checked"

start_case replaced-block-keeps-the-count
replace_in_skill 'val grandfathered = 1' 'val replacement = 1'
expect_check fail replaced-block-keeps-the-count "" "not compile-checked"

start_case new-marked-block
printf '\n<!-- compile-check -->\n```scala\nval markedNew = 1\n```\n' >> "$REPO/$SKILL"
expect_check pass new-marked-block main

start_case grandfathered-block-gets-marked
awk 'BEGIN { seen = 0 }
     /^```scala$/ { seen++; if (seen == 2) print "<!-- compile-check -->" }
     { print }' "$REPO/$SKILL" > "$REPO/$SKILL.new" && mv "$REPO/$SKILL.new" "$REPO/$SKILL"
expect_check fail marked-block-still-in-baseline "" "out of date"
regenerate_baseline
expect_check pass marked-block-leaves-baseline main

start_case removed-block-leaves-stale-baseline
printf '# demo\n' > "$REPO/$SKILL"
expect_check fail removed-block-leaves-stale-baseline "" "out of date"
regenerate_baseline
expect_check pass deleted-blocks-leave-the-baseline main

start_case unsupported-scala-language
add_to_skill $'\n```scala3\nval viaAlias = 1\n```'
expect_check fail unsupported-scala-language-reaches-the-check "" "unsupported Scala fence language"

start_case unrecognized-scala-fence
add_to_skill $'\n1234567890. ```scala'
expect_check fail unrecognized-scala-fence-reaches-the-check "" "was not read as one"

start_case unknown-compile-check-marker
add_to_skill $'\n<!-- compile-check-jvm -->\n```scala\nval typo = 1\n```'
expect_check fail unknown-compile-check-marker "" "unknown compile-check marker"

start_case scala-fence-quoted-inside-indented-code
add_to_skill $'\ntext\n\n    > ```scala\n    > val hidden = 1\n    > ```'
expect_check fail scala-fence-quoted-inside-indented-code "" "indented 4+ columns"

start_case grandfathered-block-refenced-as-text
rewrite_grandfathered_block same '```text' '```'
expect_check fail refenced-block-leaves-a-stale-baseline "" "out of date"
regenerate_baseline
expect_check pass refenced-block-with-regenerated-baseline-alone
expect_check pass refenced-block-is-annotated-against-base main "non-scala code block is not compiled"
expect_check pass refenced-block-annotates-the-vanished-block main "is gone or changed"

start_case edited-block-refenced-as-text
rewrite_grandfathered_block edit '```text' '```'
regenerate_baseline
expect_check pass edited-block-refenced-as-text-against-base main "::warning file=framework/.skeleton/.agents/skills/demo/SKILL.md,line="

start_case edited-block-refenced-without-a-language
rewrite_grandfathered_block edit '```' '```'
regenerate_baseline
expect_check pass edited-block-refenced-without-a-language-against-base main "non-scala code block is not compiled"

start_case edited-block-wrapped-in-a-longer-fence
rewrite_grandfathered_block edit '````markdown' '````'
regenerate_baseline
expect_check pass edited-block-wrapped-in-a-longer-fence-against-base main "non-scala code block is not compiled"

start_case edited-block-turned-into-indented-code
rewrite_grandfathered_block indent
regenerate_baseline
expect_check pass edited-block-turned-into-indented-code-against-base main "non-scala code block is not compiled"

start_case edited-block-wrapped-in-a-pre-element
rewrite_grandfathered_block edit '<pre><code>' '</code></pre>'
regenerate_baseline
expect_check pass edited-block-wrapped-in-a-pre-element-against-base main "non-scala code block is not compiled"

start_case grandfathered-block-deleted-on-its-own
rewrite_grandfathered_block delete
regenerate_baseline
expect_check pass grandfathered-block-deleted-on-its-own-against-base main "is gone or changed"

start_case example-inside-a-longer-fence
add_to_skill $'\n````markdown\n<!-- compile-check -->\n```scala\nval documented = 1\n```\n````'
expect_check pass example-inside-a-longer-fence main

start_case new-skipped-block-needs-no-baseline-entry
add_to_skill $'\n<!-- compile-check-skip: wrong on purpose -->\n```scala\nval wrong = 1\n```'
expect_check pass new-skipped-block-needs-no-baseline-entry-alone
expect_check pass new-skipped-block-is-annotated-against-base main "::warning file=framework/.skeleton/.agents/skills/demo/SKILL.md,line="
expect_check pass skipped-block-annotation-carries-the-reason main "wrong on purpose"

start_case skip-marker-without-a-reason
add_to_skill $'\n<!-- compile-check-skip:   -->\n```scala\nval wrong = 1\n```'
expect_check fail skip-marker-without-a-reason "" "needs a reason"

start_case edited-skipped-block
add_to_skill $'\n<!-- compile-check-skip: wrong on purpose -->\n```scala\nval wrong = 1\n```'
git_in_repo commit -q -am skipped
git_in_repo branch -f skipped-base
replace_in_skill 'val wrong = 1' 'val wrong = 2'
expect_check pass edited-skipped-block-needs-no-baseline-change ""
expect_check pass edited-skipped-block-is-annotated-against-base skipped-base "::warning"

start_case edited-skipped-block-beside-an-edited-text-block
add_to_skill $'\n<!-- compile-check-skip: wrong on purpose -->\n```scala\nval wrong = 1\n```\n\n```text\nplain\n```'
git_in_repo commit -q -am skipped
git_in_repo branch -f skipped-text-base
replace_in_skill 'val wrong = 1' 'val wrong = 2'
replace_in_skill 'plain' 'plain v2'
expect_check pass edited-skipped-block-beside-an-edited-text-block skipped-text-base "::warning"

start_case grandfathered-block-moved-to-a-sibling-file
mkdir -p "$(dirname "$REPO/$SIBLING")"
printf '```scala\nval grandfathered = 1\n```\n' > "$REPO/$SIBLING"
rewrite_grandfathered_block delete
regenerate_baseline
expect_check pass grandfathered-block-moved-to-a-sibling-file main

start_case grandfathered-block-moved-to-another-skill-as-text
mkdir -p "$(dirname "$REPO/$OTHER_SKILL")"
printf '```text\nval grandfathered = 1\n```\n' > "$REPO/$OTHER_SKILL"
rewrite_grandfathered_block delete
regenerate_baseline
expect_check pass grandfathered-block-moved-to-another-skill-as-text main "non-scala code block is not compiled"

start_case new-unmarked-block-in-a-sibling-file
mkdir -p "$(dirname "$REPO/$SIBLING")"
printf '```scala\nval inSibling = 1\n```\n' > "$REPO/$SIBLING"
expect_check fail new-unmarked-block-in-a-sibling-file "" "demo/references/more.md:1: a new or edited scala block is not compile-checked"

start_case generated-ui-kit-references-are-not-checked
mkdir -p "$(dirname "$REPO/$GENERATED_REFERENCE")"
printf '```scala\nval generated = 1\n```\n' > "$REPO/$GENERATED_REFERENCE"
expect_check pass generated-ui-kit-references-are-not-checked main

start_case base-skills-unsplittable
git_in_repo checkout -q -B bad-base main
add_to_skill $'\n```scala3\nval viaAlias = 1\n```'
git_in_repo commit -q -am bad-base
git_in_repo checkout -q -B fixes-bad-base
git_in_repo checkout -q main -- "$SKILL"
expect_check fail base-skills-unsplittable bad-base "base revision $(git_in_repo rev-parse bad-base): framework/.skeleton/.agents/skills/demo/SKILL.md"
expect_check fail base-split-failure-names-the-remedy bad-base "Land the skill fix in its own PR"

start_case skills-unreadable-at-base
blob="$(git_in_repo rev-parse "main:$SKILL")"
rm "$REPO/.git/objects/${blob:0:2}/${blob:2}"
expect_check fail skills-unreadable-at-base main "cannot read"

echo "all cases passed"
