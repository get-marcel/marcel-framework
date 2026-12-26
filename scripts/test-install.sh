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

mkdir "$fixture_root/bin"
cat > "$fixture_root/bin/java" <<'EOF'
#!/usr/bin/env bash
[ -n "$JAVA_STUB_VERSION" ] || { echo "no Java runtime here" >&2; exit 1; }
echo "    java.specification.version = $JAVA_STUB_VERSION" >&2
EOF
# Serves $CURL_STUB_FILE for every URL, or else the files of $CURL_STUB_SITE.
cat > "$fixture_root/bin/curl" <<'EOF'
#!/usr/bin/env bash
output=/dev/stdout
while [ "$#" -gt 1 ]; do
  [ "$1" != -o ] || output="$2"
  shift
done
served="${CURL_STUB_FILE:-$CURL_STUB_SITE/${1#https://}}"
[ -f "$served" ] || { echo "curl stub: nothing at $1" >&2; exit 22; }
cat "$served" > "$output"
EOF
chmod +x "$fixture_root/bin/java" "$fixture_root/bin/curl"
export PATH="$fixture_root/bin:$PATH" JAVA_STUB_VERSION=99
export CURL_STUB_SITE="$fixture_root/site"

export HOME="$fixture_root/home with space" SHELL=/bin/zsh
unset ZDOTDIR XDG_CONFIG_HOME MARCEL_HOME MARCEL_VERSION MARCEL_SDK_URL
mkdir "$HOME"

release_list="$CURL_STUB_SITE/api.github.com/repos/get-marcel/marcel-framework/releases?per_page=1"
mkdir -p "$(dirname "$release_list")"

publish() {
  local sdk="$fixture_root/marcel-sdk"
  local release="$CURL_STUB_SITE/github.com/get-marcel/marcel-framework/releases/download/v$1"
  rm -rf "$sdk"
  mkdir -p "$sdk/framework" "$sdk/infra/app-sdk" "$release"
  echo "$1" > "$sdk/framework/version.txt"
  printf '#!/usr/bin/env bash\necho "marcel %s"\n' "$1" > "$sdk/marcel"
  chmod +x "$sdk/marcel"
  cp "$repository_root/infra/app-sdk/check-java.sh" "$sdk/infra/app-sdk/"
  tar -czf "$release/marcel-sdk-$1.tar.gz" -C "$fixture_root" marcel-sdk
  printf '[\n  {\n    "tag_name": "v%s",\n    "prerelease": true\n  }\n]\n' "$1" > "$release_list"
}

install() {
  bash < "$repository_root/install.sh" > "$fixture_root/output" 2>&1
}

expect_marcel() {
  local actual
  actual="$(bash -c 'source "$1"; marcel' _ "$2")" || fail "$1: marcel does not run"
  [ "$actual" = "marcel $3" ] || fail "$1: got '$actual'"
  [ "$(ls -A "$HOME/.marcel")" = sdk ] || fail "$1: left files behind"
}

expect_output() {
  grep -qF "$2" "$fixture_root/output" || fail "$1: did not say '$2'"
}

echo '[]' > "$release_list"
! install || fail "no release: installed"
expect_output "no release" "no release is published"

publish 1.0.0
install || fail "a first install"
expect_marcel "a first install" "$HOME/.zshrc" 1.0.0
! grep -q "Marcel needs Java" "$fixture_root/output" || fail "a first install: warned about Java"

publish 2.0.0
install || fail "an update"
expect_marcel "an update" "$HOME/.zshrc" 2.0.0
[ "$(grep -c PATH "$HOME/.zshrc")" -eq 1 ] || fail "an update: repeated the PATH line"

MARCEL_VERSION=1.0.0 install || fail "a chosen version"
expect_marcel "a chosen version" "$HOME/.zshrc" 1.0.0

echo "not an archive" > "$fixture_root/broken"
! CURL_STUB_FILE="$fixture_root/broken" MARCEL_VERSION=2.0.0 install \
  || fail "a broken archive: installed"
expect_output "a broken archive" "is not an SDK archive"
expect_marcel "a broken archive" "$HOME/.zshrc" 1.0.0

for version in 8 1.8 17; do
  JAVA_STUB_VERSION="$version" install || fail "Java $version: failed"
  expect_output "Java $version" "yours is Java $version."
done
JAVA_STUB_VERSION="" install || fail "a broken Java: failed"
expect_output "a broken Java" "no Java runtime here"
JAVA_STUB_VERSION=unknown install || fail "an unreadable Java version: failed"
expect_output "an unreadable Java version" "java does not say its version"

SHELL=/bin/bash install || fail "bash"
case "$(uname -s)" in Darwin) profile=.bash_profile ;; *) profile=.bashrc ;; esac
expect_marcel "bash" "$HOME/$profile" 2.0.0

packed="$fixture_root/packed"
mkdir -p "$packed/sdk" "$packed/framework/scripts" "$packed/infra"
cp "$repository_root/marcel" "$packed/"
cp "$repository_root/framework/scripts/use-framework-repository.sh" "$packed/framework/scripts/"
cp -R "$repository_root/infra/app-sdk" "$packed/infra/"
touch "$packed/sdk/marcel-cli.jar"
export CURL_STUB_FILE="$fixture_root/broken"
for command in "app verify" build "scala-cli version"; do
  ! "$packed/marcel" $command > "$fixture_root/output" 2>&1 || fail "marcel $command: succeeded"
  expect_output "marcel $command" "the scala-cli download is corrupt"
  [ -z "$(ls -A "$HOME/.marcel/bin")" ] || fail "marcel $command: left files behind"
done
"$packed/marcel" i18n check > "$fixture_root/output" 2>&1 || fail "marcel i18n needs scala-cli"
