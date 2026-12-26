#!/usr/bin/env bash
FRAMEWORK_SCRIPTS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

framework_version_kind() {
  local kind="${MARCEL_FRAMEWORK_VERSION_KIND:---dev}"
  case "$kind" in
    --release|--dev) printf '%s' "$kind" ;;
    *) echo "MARCEL_FRAMEWORK_VERSION_KIND must be --release or --dev, got '$kind'" >&2
       return 1 ;;
  esac
}

# Coursier reads the directory as a URL; the C locale encodes it by byte.
coursier_repositories() {
  local LC_ALL=C url="file://" index character code
  for ((index = 0; index < ${#1}; index++)); do
    character="${1:index:1}"
    case "$character" in
      [A-Za-z0-9/._~-]) url+="$character" ;;
      *) code="$(printf '%02X' "'$character")"
         url+="%${code: -2}" ;;
    esac
  done
  printf 'ivy2Local|central|%s' "$url"
}

# A caller's `||` disables errexit, so each step returns explicitly.
use_framework_repository() {
  local kind="$1" scratch="$2" repository="${MARCEL_FRAMEWORK_REPOSITORY:-}"
  local framework_version="$FRAMEWORK_SCRIPTS_DIR/framework-version.sh"
  # The packed SDK's repository was verified when it was packed.
  local is_packed="${MARCEL_FRAMEWORK_REPOSITORY_IS_PACKED:-false}"
  if [ "$is_packed" != true ] && ! command -v unzip >/dev/null; then
    echo "unzip is not installed, and publishing the framework needs it" >&2
    return 1
  fi
  if [ -z "$repository" ] && [ "$kind" = "--dev" ]; then
    bash "$framework_version" publish --dev --local >&2 || return 1
    return 0
  fi
  repository="${repository:-$scratch/framework-repository}"
  case "$repository" in
    /*) ;;
    *) echo "framework repository must be an absolute path: $repository" >&2; return 1 ;;
  esac
  mkdir -p "$repository" || return 1
  if [ "$is_packed" != true ]; then
    bash "$framework_version" publish "$kind" "$repository" >&2 || return 1
  fi
  COURSIER_REPOSITORIES="$(coursier_repositories "$repository")"
  export COURSIER_REPOSITORIES
}
