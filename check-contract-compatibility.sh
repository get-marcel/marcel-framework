#!/usr/bin/env bash
# Usage: check-contract-compatibility.sh [<base-ref>]  (default: origin/main)
set -euo pipefail
cd "$(dirname "$0")"

BASE_REF="${1:-origin/main}"
OPENAPI_DIR="contracts/openapi"
CONFIG_DIR="tools/contract-compatibility"
DIRECTIONS_FILE="$CONFIG_DIR/directions.txt"
SKILL=".agents/skills/cross-service-breaking-changes/SKILL.md"
OASDIFF_VERSION="1.32.1"

if [ "$#" -gt 1 ]; then
  echo "usage: $0 [<base-ref>]" >&2
  exit 2
fi

oasdiff_release_asset() {
  case "$(uname -s)/$(uname -m)" in
    Darwin/*) echo "darwin_all e4d74b7e2dfb9d4819e7fc720c905ec86547e4637ac270a2b0187c0f1fb7187e" ;;
    Linux/x86_64) echo "linux_amd64 7c8939fc49b75ee11fec66a5b83b37a2fca6aee109fed85013b1ba2ac2a1ee7f" ;;
    Linux/aarch64 | Linux/arm64) echo "linux_arm64 32fff58a120f75a723d6c2422444691c37fa6813fed61d23f53dbcb604b30f6d" ;;
    *)
      echo "ERROR: no pinned oasdiff release for $(uname -s)/$(uname -m)" >&2
      return 1
      ;;
  esac
}

sha256_of() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | cut -d' ' -f1
  else
    shasum -a 256 "$1" | cut -d' ' -f1
  fi
}

# parse_directions <label>: prints stdin's rows; fails on a malformed one.
parse_directions() {
  local label="$1" row_number=0 is_valid=true row_document direction extra
  while read -r row_document direction extra || [ -n "$row_document" ]; do
    row_number=$((row_number + 1))
    case "$row_document" in '' | '#'*) continue ;; esac
    if [ -z "$direction" ] || [ -n "$extra" ]; then
      echo "ERROR: $label:$row_number needs exactly 2 columns" >&2
      is_valid=false
      continue
    fi
    case "$direction" in
      forward | inverted | inverted-app-served) echo "$row_document $direction" ;;
      *)
        echo "ERROR: $label:$row_number has the unknown direction '$direction'" >&2
        is_valid=false
        ;;
    esac
  done
  [ "$is_valid" = true ]
}

# directions_of <document> <parsed rows>
directions_of() {
  local document="$1" rows="$2" row_document direction
  while read -r row_document direction; do
    if [ "$row_document" = "$document" ]; then
      echo "$direction"
    fi
  done <<<"$rows"
}

# install_oasdiff <work dir>: prints the path of the verified pinned oasdiff.
install_oasdiff() {
  local target_dir="$1" release_asset platform expected_sha
  release_asset="$(oasdiff_release_asset)"
  read -r platform expected_sha <<<"$release_asset"
  local cache_dir="${XDG_CACHE_HOME:-$HOME/.cache}/marcel/oasdiff-$OASDIFF_VERSION"
  local archive_name="oasdiff_${OASDIFF_VERSION}_${platform}.tar.gz"
  local archive="$cache_dir/$archive_name"
  if [ ! -f "$archive" ] || [ "$(sha256_of "$archive")" != "$expected_sha" ]; then
    local url="https://github.com/oasdiff/oasdiff/releases/download/v$OASDIFF_VERSION/$archive_name"
    mkdir -p "$cache_dir"
    echo "Downloading oasdiff $OASDIFF_VERSION ($platform)" >&2
    curl --fail --silent --show-error --location --output "$target_dir/$archive_name" "$url"
    local actual_sha
    actual_sha="$(sha256_of "$target_dir/$archive_name")"
    if [ "$actual_sha" != "$expected_sha" ]; then
      echo "ERROR: $archive_name has sha256 $actual_sha, expected $expected_sha" >&2
      return 1
    fi
    mv -f "$target_dir/$archive_name" "$archive"
  fi
  tar -xzf "$archive" -C "$target_dir" oasdiff
  echo "$target_dir/oasdiff"
}

# severity_levels_of <direction> <merge base> <work dir>: merge base's first.
severity_levels_of() {
  local direction="$1" merge_base_commit="$2" target_dir="$3"
  local levels_path="$CONFIG_DIR/$direction.levels"
  local merge_base_levels="$target_dir/merge-base-$direction.levels"
  if git show "$merge_base_commit:$levels_path" >"$merge_base_levels" 2>/dev/null; then
    echo "$merge_base_levels"
  elif [ -f "$levels_path" ]; then
    echo "$levels_path"
  else
    echo "ERROR: $levels_path is missing" >&2
    return 1
  fi
}

# compare <oasdiff> <document> <direction> <levels> <merge-base file> <PR file>
compare() {
  local oasdiff="$1" document="$2" direction="$3" severity_levels="$4"
  local merge_base_file="$5" pr_file="$6" base_file revision_file direction_description
  case "$direction" in
    forward)
      base_file="$merge_base_file" revision_file="$pr_file"
      direction_description="an older reader meets this PR's provider; changes read merge base -> PR"
      ;;
    inverted | inverted-app-served)
      base_file="$pr_file" revision_file="$merge_base_file"
      direction_description="this PR's reader meets an older provider; changes read PR -> merge base"
      ;;
  esac
  echo
  echo "== $document: $direction ($direction_description) =="
  local oasdiff_status=0
  "$oasdiff" changelog --color never --fail-on ERR --allow-external-refs=false \
    --severity-levels "$severity_levels" "$base_file" "$revision_file" ||
    oasdiff_status=$?
  case "$oasdiff_status" in
    0) return 0 ;;
    1) echo "BREAKING: $document ($direction)" ;;
    *) echo "ERROR: oasdiff could not compare $document ($direction)" ;;
  esac
  return 1
}

pr_rows="$(parse_directions "$DIRECTIONS_FILE" <"$DIRECTIONS_FILE")"
merge_base="$(git merge-base "$BASE_REF" HEAD)" || {
  echo "ERROR: cannot resolve the merge base with $BASE_REF (shallow clone? fetch more history)" >&2
  exit 1
}
merge_base_rows=""
if git cat-file -e "$merge_base:$DIRECTIONS_FILE" 2>/dev/null; then
  merge_base_rows="$(git show "$merge_base:$DIRECTIONS_FILE" |
    parse_directions "$DIRECTIONS_FILE at the merge base")"
fi
work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir"' EXIT
mkdir "$work_dir/merge-base"
oasdiff_binary="$(install_oasdiff "$work_dir")"

echo "Comparing $OPENAPI_DIR with merge base ${merge_base:0:12} of $BASE_REF (oasdiff $OASDIFF_VERSION)"

failures=""
pr_documents=""
if [ -d "$OPENAPI_DIR" ]; then
  pr_documents="$(find "$OPENAPI_DIR" -maxdepth 1 -name "*.openapi.json" -exec basename {} \; | sort)"
fi
merge_base_tree="$(git ls-tree --name-only "$merge_base" -- "$OPENAPI_DIR/")"
merge_base_documents="$(printf '%s\n' "$merge_base_tree" | sed "s|^$OPENAPI_DIR/||" |
  { grep '\.openapi\.json$' || true; })"

for document_file in $merge_base_documents; do
  if ! grep -qxF "$document_file" <<< "$pr_documents"; then
    echo
    echo "REMOVED: $document_file exists at the merge base but not in this PR"
    failures="$failures ${document_file%.openapi.json}(removed)"
  fi
done

for document_file in $pr_documents; do
  document="${document_file%.openapi.json}"
  pr_directions="$(directions_of "$document" "$pr_rows")"
  if [ -z "$pr_directions" ]; then
    echo
    echo "UNDECLARED: $document has no row in $DIRECTIONS_FILE; declare who can be older (see $SKILL)"
    failures="$failures $document(undeclared)"
    continue
  fi
  if ! grep -qxF "$document_file" <<< "$merge_base_documents"; then
    echo
    echo "== $document: new document, nothing to compare =="
    continue
  fi
  document_directions="$(directions_of "$document" "$merge_base_rows")"
  if [ -z "$document_directions" ]; then
    document_directions="$pr_directions"
  elif [ "$document_directions" != "$pr_directions" ]; then
    echo
    echo "NOTE: $document's rows changed in this PR; they apply once it merges"
  fi
  git show "$merge_base:$OPENAPI_DIR/$document_file" >"$work_dir/merge-base/$document_file"
  while read -r direction; do
    severity_levels="$(severity_levels_of "$direction" "$merge_base" "$work_dir")"
    compare "$oasdiff_binary" "$document" "$direction" "$severity_levels" \
      "$work_dir/merge-base/$document_file" "$OPENAPI_DIR/$document_file" ||
      failures="$failures $document($direction)"
  done <<<"$document_directions"
done

echo
if [ -n "$failures" ]; then
  echo "FAILED:$failures"
  echo "A contract change breaks a peer that can run an older version: load $SKILL."
  exit 1
fi
echo "OK: no contract change breaks an older peer"
