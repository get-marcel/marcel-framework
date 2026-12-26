#!/usr/bin/env bash
# Installs the Marcel SDK:
#   curl -fsSL https://raw.githubusercontent.com/get-marcel/marcel-framework/main/install.sh | bash
#
# MARCEL_HOME      where to install (default: ~/.marcel)
# MARCEL_VERSION   the release to install (default: the newest)
# MARCEL_SDK_URL   an SDK archive to install instead of a release
set -euo pipefail

REPOSITORY=get-marcel/marcel-framework

die() { echo "marcel install: $*" >&2; exit 1; }

newest_version() {
  local releases tag
  # The "latest" URL skips pre-releases; this list has no drafts.
  releases="$(curl -fsSL "https://api.github.com/repos/$REPOSITORY/releases?per_page=1")" \
    || die "could not ask GitHub for the newest release; set MARCEL_VERSION to choose one"
  tag="$(sed -n 's/^.*"tag_name": *"v\([^"]*\)".*$/\1/p' <<<"$releases")"
  [ -n "$tag" ] || die "no release is published at https://github.com/$REPOSITORY/releases"
  printf '%s' "$tag"
}

# Prints the file the user's shell reads, or nothing for an unknown shell.
shell_profile() {
  local candidate
  case "$(basename "${SHELL:-}")" in
    zsh) printf '%s' "${ZDOTDIR:-$HOME}/.zshrc" ;;
    fish) printf '%s' "${XDG_CONFIG_HOME:-$HOME/.config}/fish/conf.d/marcel.fish" ;;
    bash)
      if [ "$(uname -s)" != Darwin ]; then
        printf '%s' "$HOME/.bashrc"
        return
      fi
      # Login shells read only the first of these that exists.
      for candidate in .bash_profile .bash_login .profile; do
        if [ -f "$HOME/$candidate" ]; then
          printf '%s' "$HOME/$candidate"
          return
        fi
      done
      printf '%s' "$HOME/.bash_profile" ;;
  esac
}

main() {
  local home="${MARCEL_HOME:-$HOME/.marcel}" url="${MARCEL_SDK_URL:-}" version tool
  case "$(uname -s)" in
    Darwin | Linux) ;;
    *) die "needs macOS or Linux (on Windows, use WSL)" ;;
  esac
  for tool in curl tar gzip; do
    command -v "$tool" >/dev/null || die "$tool is not installed"
  done
  case "$home" in /*) ;; *) die "MARCEL_HOME must be an absolute path: $home" ;; esac

  if [ -z "$url" ]; then
    version="${MARCEL_VERSION:-}"
    [ -n "$version" ] || version="$(newest_version)"
    url="https://github.com/$REPOSITORY/releases/download/v$version/marcel-sdk-$version.tar.gz"
  fi

  mkdir -p "$home"
  STAGE="$(mktemp -d "$home/install.XXXXXX")"
  trap 'rm -rf "$STAGE"' EXIT
  echo "Downloading $url"
  curl -fL --progress-bar --retry 3 -o "$STAGE/sdk.tar.gz" "$url" || die "could not download $url"
  tar -xzf "$STAGE/sdk.tar.gz" -C "$STAGE" || die "$url is not an SDK archive"
  [ -x "$STAGE/marcel-sdk/marcel" ] || die "$url has no marcel command"

  local sdk="$home/sdk"
  [ ! -e "$sdk" ] || mv "$sdk" "$STAGE/previous"
  mv "$STAGE/marcel-sdk" "$sdk"
  echo "Installed Marcel $(cat "$sdk/framework/version.txt") in $sdk"

  local profile path_line
  profile="$(shell_profile)"
  printf -v path_line 'export PATH=%q:"$PATH"' "$sdk"
  if [ -z "$profile" ]; then
    echo "Add it to your PATH: $path_line"
  else
    mkdir -p "$(dirname "$profile")"
    if ! grep -qsxF "$path_line" "$profile"; then
      printf '\n%s\n' "$path_line" >> "$profile" || die "could not write $profile; add: $path_line"
      echo "Added marcel to your PATH in $profile"
    fi
  fi

  echo
  bash "$sdk/infra/app-sdk/check-java.sh" || echo
  echo "To start, open a new terminal, or run this in the current one:"
  echo "  $path_line"
  echo "Then create an app:"
  echo "  marcel new my-app"
}

# Last, so a download cut short runs nothing.
main
