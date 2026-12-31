#!/usr/bin/env bash
# Owns marcel/framework-version.txt, the version a framework jar carries.
set -euo pipefail
FRAMEWORK_DIR="$(cd "$(dirname "$0")/.." && pwd)"
RESOURCE="marcel/framework-version.txt"
HASH_LENGTH=12
VERSION_GRAMMAR='^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)(\+dev\.[0-9a-f]{12})?$'
IVY2_HOME="${MARCEL_IVY2_HOME:-$HOME/.ivy2}"
VENDOR_DIR="$FRAMEWORK_DIR/vendor"

# Paths, relative to framework/, whose content decides the framework version.
INPUTS=(../project ../.jvmopts shared jvm js views app-project vendor
  .skeleton/tailwind.config.js scripts/framework-version.sh)

usage() {
  echo "usage: framework-version.sh resource-dir --release|--dev" >&2
  echo "       framework-version.sh package jvm|js --release|--dev <absolute jar path>" >&2
  echo "       framework-version.sh verify --release|--dev <jar>" >&2
  echo "       framework-version.sh publish --dev --local" >&2
  echo "       framework-version.sh publish --release|--dev <absolute repository dir>" >&2
  echo "       framework-version.sh render --release|--dev <absolute workspace dir>" >&2
  echo "       framework-version.sh render-pinned <version> <absolute workspace dir>" >&2
  echo "       framework-version.sh print --release|--dev" >&2
  echo "       framework-version.sh inputs" >&2
  echo "       framework-version.sh fingerprint" >&2
  exit 2
}

die() { echo "[framework-version] $*" >&2; exit 1; }

run_sbt() {
  local command="$1" argument
  shift
  for argument in "$@"; do
    argument="${argument//\\/\\\\}"
    command+=" \"${argument//\"/\\\"}\""
  done
  SBT_OPTS="${SBT_OPTS:--Xmx4g}" "$FRAMEWORK_DIR/../scripts/sbt.sh" "$command"
}

if command -v sha256sum >/dev/null; then SHA256=(sha256sum); else SHA256=(shasum -a 256); fi

release_version() {
  local version
  version="$(tr -d '[:space:]' < "$FRAMEWORK_DIR/version.txt")"
  [[ "$version" =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]] \
    || die "framework/version.txt is not MAJOR.MINOR.PATCH: '$version'"
  printf '%s' "$version"
}

source_hash() {
  cd "$FRAMEWORK_DIR"
  local path
  for path in "${INPUTS[@]}"; do [ -e "$path" ] || die "missing framework input: $path"; done
  for path in "${INPUTS[@]}"; do
    if [ -d "$path" ]; then
      find "$path" \( -name '.*' -o -name target -o -name node_modules -o -name metals.sbt \) -prune -o -type f -print
    else
      printf '%s\n' "$path"
    fi
  done | LC_ALL=C sort | tr '\n' '\0' | xargs -0 "${SHA256[@]}" \
    | "${SHA256[@]}" | cut -c1-"$HASH_LENGTH"
}

# Prints a git object id of the inputs' content at HEAD; refuses local edits.
fingerprint() {
  local path object listing="" local_edits
  local_edits="$(git -C "$FRAMEWORK_DIR" status --porcelain -- "${INPUTS[@]}")" || exit 1
  [ -z "$local_edits" ] || die "framework inputs differ from HEAD:"$'\n'"$local_edits"
  for path in "${INPUTS[@]}"; do
    object="$(git -C "$FRAMEWORK_DIR" rev-parse --verify --quiet "HEAD:./$path")" \
      || die "framework input $path is not in HEAD"
    listing+="$object $path"$'\n'
  done
  printf '%s' "$listing" | git hash-object --stdin
}

# Command substitutions run without errexit, so every failure exits explicitly.
version_text() {
  local release hash text
  release="$(release_version)" || exit 1
  case "${1:-}" in
    --release) text="$release" ;;
    --dev)
      hash="$(source_hash)" || exit 1
      text="$release+dev.$hash" ;;
    *) usage ;;
  esac
  [[ "$text" =~ $VERSION_GRAMMAR ]] || die "malformed framework version '$text'"
  printf '%s' "$text"
}

resource_dir() {
  local text dir staged
  text="$(version_text "${1:-}")" || exit 1
  dir="$FRAMEWORK_DIR/.scala-build/framework-version/${1#--}"
  mkdir -p "$dir/$(dirname "$RESOURCE")"
  if [ "$(cat "$dir/$RESOURCE" 2>/dev/null)" != "$text" ]; then
    staged="$(mktemp "$dir.XXXXXX")"
    printf '%s' "$text" > "$staged"
    mv -f "$staged" "$dir/$RESOURCE"
  fi
  printf '%s\n' "$dir"
}

verify_jar() {
  local expected actual
  expected="$(version_text "${1:-}")" || exit 1
  actual="$(unzip -p "${2:?jar}" "$RESOURCE" 2>/dev/null)" || die "$2 does not carry $RESOURCE"
  [ "$actual" = "$expected" ] || die "$2 carries '$actual', expected '$expected'"
}

package_jar() {
  local platform="${1:-}" kind="${2:-}" out="${3:-}" dir version
  case "$platform" in jvm | js) ;; *) usage ;; esac
  case "$out" in /*) ;; *) usage ;; esac
  dir="$(resource_dir "$kind")" || exit 1
  version="$(version_text "$kind")" || exit 1
  run_sbt frameworkPackage "$platform" "$version" "$dir" "$out" >&2
  verify_jar "$kind" "$out"
}

published_jars() {
  local destination="$1" version="$2"
  if [ "$destination" = "--local" ]; then
    find "$IVY2_HOME/local/dev.marcel" -path "*/marcel-framework*/$version/jars/*.jar" 2>/dev/null || true
  else
    find "$destination" -name "marcel-framework*-$version.jar"
  fi
}

local_publication_is_complete() {
  local kind="$1" version="$2" jar version_dir
  local -a jars
  jars=()
  while IFS= read -r jar; do jars+=("$jar"); done < <(published_jars --local "$version")
  [ "${#jars[@]}" -eq 3 ] || return 1
  for jar in "${jars[@]}"; do
    version_dir="$(dirname "$(dirname "$jar")")"
    [ -f "$version_dir/ivys/ivy.xml" ] || return 1
    compgen -G "$version_dir/poms/*.pom" >/dev/null || return 1
    ( verify_jar "$kind" "$jar" ) >/dev/null 2>&1 || return 1
  done
}

repository_publication_is_complete() {
  local kind="$1" version="$2" repository="$3" artifact base
  for artifact in marcel-framework_3 marcel-framework_sjs1_3 marcel-framework-views_3; do
    base="$repository/dev/marcel/$artifact/$version/$artifact-$version"
    [ -f "$base.pom" ] || return 1
    [ -f "$base.jar" ] || return 1
    ( verify_jar "$kind" "$base.jar" ) >/dev/null 2>&1 || return 1
  done
}

# Readers may see the target at any time, so it is replaced atomically.
install_file() {
  local source="$1" target="$2" staged
  cmp -s "$source" "$target" && return 0
  mkdir -p "$(dirname "$target")"
  staged="$(mktemp "$target.XXXXXX")"
  cp "$source" "$staged"
  mv -f "$staged" "$target"
}

publish_vendored_to_repository() {
  local repository="$1" file
  while IFS= read -r file; do
    install_file "$VENDOR_DIR/maven/$file" "$repository/$file"
  done < <(cd "$VENDOR_DIR/maven" && find . -type f | sed 's|^\./||')
}

publish_vendored_to_ivy_local() {
  local descriptor version_dir organisation module revision maven_dir target
  while IFS= read -r descriptor; do
    version_dir="${descriptor%/ivys/ivy.xml}"
    IFS=/ read -r organisation module revision <<< "$version_dir"
    maven_dir="$VENDOR_DIR/maven/${organisation//.//}/$module/$revision"
    target="$IVY2_HOME/local/$version_dir"
    install_file "$maven_dir/$module-$revision.jar" "$target/jars/$module.jar"
    install_file "$maven_dir/$module-$revision-sources.jar" "$target/srcs/$module-sources.jar"
    install_file "$maven_dir/$module-$revision.pom" "$target/poms/$module.pom"
    install_file "$VENDOR_DIR/ivy/$descriptor" "$target/ivys/ivy.xml"
  done < <(cd "$VENDOR_DIR/ivy" && find . -path '*/ivys/ivy.xml' | sed 's|^\./||')
}

publish_framework() {
  local kind="${1:-}" destination="${2:-}" version dir jar location
  local -a publish_target publish_vendored is_complete jars
  version="$(version_text "$kind")" || exit 1
  case "$destination" in
    --local)
      [ "$kind" = "--dev" ] || usage
      location=ivy-local
      publish_target=(local "$IVY2_HOME")
      publish_vendored=(publish_vendored_to_ivy_local)
      is_complete=(local_publication_is_complete "$kind" "$version") ;;
    /*)
      location="$destination"
      publish_target=(maven "$destination")
      publish_vendored=(publish_vendored_to_repository "$destination")
      is_complete=(repository_publication_is_complete "$kind" "$version" "$destination") ;;
    *) usage ;;
  esac
  "${publish_vendored[@]}"
  if "${is_complete[@]}"; then
    echo "framework $version is already in $location"
    echo "$version"
    return 0
  fi
  dir="$(resource_dir "$kind")" || exit 1
  # Fresh JVM: a cancelled publish dies with its caller, not with a server.
  MARCEL_SBT_BATCH=1 run_sbt frameworkPublish "$version" "$dir" "${publish_target[@]}" >&2
  jars=()
  while IFS= read -r jar; do jars+=("$jar"); done < <(published_jars "$destination" "$version")
  [ "${#jars[@]}" -eq 3 ] || die "expected a jvm, a js and a views jar for $version, found ${#jars[@]}"
  for jar in "${jars[@]}"; do verify_jar "$kind" "$jar"; done
  echo "$version"
}

# A framework update changes versions and single values, so none counts.
dropped_settings() {
  local new_project="$1" previous_file="$2"
  printf '%s\n' "$new_project" | awk '
    !/^\/\/> using / { next }
    { key = $3; values = substr($0, index($0, key) + length(key)) }
    NR == FNR { template_keys[key] = 1 }
    (key in template_keys) && key != "options" && key != "dep" { next }
    {
      while (match(values, /"[^"]*"|[^ ,"]+/)) {
        value = substr(values, RSTART, RLENGTH)
        values = substr(values, RSTART + RLENGTH)
        setting = value
        gsub(/"/, "", setting)
        if (key == "dep") sub(/:[^:]*$/, "", setting)
        if (NR == FNR) template_settings[key, setting] = 1
        else if (!((key, setting) in template_settings)) print "  " key " " value
      }
    }' - "$previous_file"
}

write_project() {
  local version="$1" workspace="$2" template rendered staged dropped
  case "$workspace" in /*) ;; *) usage ;; esac
  while IFS= read -r template; do
    rendered="$workspace/${template%.template}"
    mkdir -p "$(dirname "$rendered")"
    # `marcel dev` rebuilds an app whose files were written.
    staged="$(sed "s/@FRAMEWORK_VERSION@/$version/g" "$FRAMEWORK_DIR/app-project/$template")"
    [ "$staged" != "$(cat "$rendered" 2>/dev/null)" ] || continue
    dropped=""
    [ ! -f "$rendered" ] || dropped="$(dropped_settings "$staged" "$rendered")"
    printf '%s\n' "$staged" > "$rendered"
    [ -z "$dropped" ] || printf '%s\n' \
      "WARNING: ${template%.template} was written again without these settings:" "$dropped" \
      "If you added them, put them in app-deps.scala. The top of ${template%.template} says how." >&2
  done < <(cd "$FRAMEWORK_DIR/app-project" && find . -name '*.scala.template' -type f | sed 's|^\./||')
}

render_project() {
  local version
  version="$(version_text "${1:-}")" || exit 1
  write_project "$version" "${2:-}"
}

render_pinned_project() {
  local version="${1:-}"
  [[ "$version" =~ $VERSION_GRAMMAR ]] || usage
  write_project "$version" "${2:-}"
}

case "${1:-}" in
  resource-dir) resource_dir "${2:-}" ;;
  package) package_jar "${2:-}" "${3:-}" "${4:-}" ;;
  verify) verify_jar "${2:-}" "${3:-}" ;;
  publish) publish_framework "${2:-}" "${3:-}" ;;
  render) render_project "${2:-}" "${3:-}" ;;
  render-pinned) render_pinned_project "${2:-}" "${3:-}" ;;
  print) version_text "${2:-}"; echo ;;
  inputs) printf '%s\n' "${INPUTS[@]}" ;;
  fingerprint) fingerprint ;;
  *) usage ;;
esac
