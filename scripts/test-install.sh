#!/usr/bin/env bash
set -euo pipefail

repository_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture_root="$(mktemp -d)"
trap 'rm -rf "$fixture_root"' EXIT

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  cat "$fixture_root/output" >&2
  exit 1
}

# A java command that reports the version in $JAVA_STUB_VERSION, if any.
mkdir "$fixture_root/bin"
cat > "$fixture_root/bin/java" <<'EOF'
#!/usr/bin/env bash
[ -n "$JAVA_STUB_VERSION" ] || exit 1
echo "    java.specification.version = $JAVA_STUB_VERSION" >&2
EOF
chmod +x "$fixture_root/bin/java"
export PATH="$fixture_root/bin:$PATH" JAVA_STUB_VERSION=99

export HOME="$fixture_root/home with space" SHELL=/bin/zsh
unset ZDOTDIR XDG_CONFIG_HOME MARCEL_HOME MARCEL_VERSION
mkdir "$HOME"

pack_sdk() {
  local sdk="$fixture_root/marcel-sdk"
  rm -rf "$sdk"
  mkdir -p "$sdk/framework" "$sdk/infra/app-sdk"
  echo "$1" > "$sdk/framework/version.txt"
  printf '#!/usr/bin/env bash\necho "marcel %s"\n' "$1" > "$sdk/marcel"
  chmod +x "$sdk/marcel"
  cp "$repository_root/infra/app-sdk/check-java.sh" "$sdk/infra/app-sdk/"
  tar -czf "$fixture_root/sdk-$1.tar.gz" -C "$fixture_root" marcel-sdk
}

install() {
  MARCEL_SDK_URL="file://$fixture_root/$1" bash < "$repository_root/install.sh" \
    > "$fixture_root/output" 2>&1
}

expect_marcel() {
  local actual
  actual="$(bash -c 'source "$1"; marcel' _ "$2")" || fail "$1: marcel does not run"
  [ "$actual" = "marcel $3" ] || fail "$1: got '$actual'"
  [ "$(ls -A "$HOME/.marcel")" = sdk ] || fail "$1: left files behind"
}

pack_sdk 1.0.0
pack_sdk 2.0.0
install sdk-1.0.0.tar.gz || fail "a first install"
expect_marcel "a first install" "$HOME/.zshrc" 1.0.0
! grep -q "Marcel needs Java" "$fixture_root/output" || fail "a first install: warned about Java"

install sdk-2.0.0.tar.gz || fail "an update"
expect_marcel "an update" "$HOME/.zshrc" 2.0.0
[ "$(grep -c PATH "$HOME/.zshrc")" -eq 1 ] || fail "an update: repeated the PATH line"

echo "not an archive" > "$fixture_root/broken.tar.gz"
! install broken.tar.gz || fail "a broken archive: installed"
expect_marcel "a broken archive" "$HOME/.zshrc" 2.0.0

for version in "" 8 1.8 17; do
  JAVA_STUB_VERSION="$version" install sdk-2.0.0.tar.gz || fail "Java '$version': failed"
  grep -q "Marcel needs Java" "$fixture_root/output" || fail "Java '$version': no warning"
done

SHELL=/bin/bash install sdk-1.0.0.tar.gz || fail "bash"
case "$(uname -s)" in Darwin) profile=.bash_profile ;; *) profile=.bashrc ;; esac
expect_marcel "bash" "$HOME/$profile" 1.0.0
