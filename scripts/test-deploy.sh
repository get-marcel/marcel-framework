#!/usr/bin/env bash
# Runs `marcel deploy` against stand-ins for fly, npx, curl and the app build.
set -euo pipefail

repository_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture_root="$(mktemp -d)"
trap 'rm -rf "$fixture_root"' EXIT

fail() {
  printf 'FAIL: %s\n' "$1" >&2
  cat "$fixture_root/output" "$CALLS" >&2
  exit 1
}

sdk="$fixture_root/sdk with space"
mkdir -p "$fixture_root/bin" "$sdk/infra/app-sdk" "$sdk/infra/app-image"
cp "$repository_root/marcel" "$sdk/"
cp "$repository_root/infra/app-sdk/deploy.sh" "$sdk/infra/app-sdk/"
cp "$repository_root/infra/app-image/fly.toml" "$sdk/infra/app-image/"
cat > "$sdk/infra/app-sdk/build-image.sh" <<'EOS'
echo build >> "$CALLS"
[ -z "${BUILD_FAILS:-}" ]
EOS

# Keeps the names of the app's secrets in $FLY_SECRETS.
cat > "$fixture_root/bin/fly" <<'EOS'
#!/usr/bin/env bash
echo "fly $*" >> "$CALLS"
case "$1 $2" in
  "secrets list") sed 's/.*/{"Name": "&"}/' "$FLY_SECRETS" ;;
  "secrets import") tee -a "$FLY_IMPORTED" | cut -d= -f1 >> "$FLY_SECRETS" ;;
  "storage create")
    [ -z "${STORAGE_FAILS:-}" ] || { echo "Error: accept the terms"; exit 1; }
    printf 'AWS_ACCESS_KEY_ID\nAWS_SECRET_ACCESS_KEY\n' >> "$FLY_SECRETS"
    printf 'Your project is ready.\nAWS_ACCESS_KEY_ID: tid_x\nAWS_SECRET_ACCESS_KEY: tsec_x\n' ;;
esac
EOS
cat > "$fixture_root/bin/npx" <<'EOS'
#!/usr/bin/env bash
echo "npx $* as $AWS_ACCESS_KEY_ID $AWS_SECRET_ACCESS_KEY" >> "$CALLS"
[ -z "${LOCATION_FAILS:-}" ]
EOS
cat > "$fixture_root/bin/curl" <<'EOS'
#!/usr/bin/env bash
url="${!#}"
echo "curl $url" >> "$CALLS"
case "$url" in
  */bootstrap-status) echo "{\"needsFirstAdmin\":${NEEDS_ADMIN:-false},\"emailEnabled\":true}" ;;
  */bootstrap) cat > "$BOOTSTRAP_BODY" ;;
esac
EOS
chmod +x "$fixture_root"/bin/*
export PATH="$fixture_root/bin:$PATH" CALLS="$fixture_root/calls"
export FLY_SECRETS="$fixture_root/secrets" FLY_IMPORTED="$fixture_root/imported"
export BOOTSTRAP_BODY="$fixture_root/bootstrap"
app="$fixture_root/my app"

new_app() {
  rm -rf "$app"
  mkdir "$app"
  touch "$app/project.scala"
  : > "$FLY_SECRETS"
  : > "$FLY_IMPORTED"
}

deploy() {
  : > "$CALLS"
  "$sdk/marcel" deploy --workspace "$app" "$@" > "$fixture_root/output" 2>&1
}

expect_output() { grep -qF -- "$2" "$fixture_root/output" || fail "$1: did not say '$2'"; }
expect_call() { grep -qE -- "$2" "$CALLS" || fail "$1: no call '$2'"; }
expect_no_call() { ! grep -qE -- "$2" "$CALLS" || fail "$1: made the call '$2'"; }

new_app
! deploy || fail "no name: deployed"
expect_output "no name" "needs --name"
! deploy --name 'my"app' || fail "a bad name: deployed"
! deploy --name shop --admin 'a"b@example.com' || fail "a bad email: deployed"
expect_no_call "bad options" "fly (apps|storage|deploy)"

! BUILD_FAILS=1 deploy --name shop || fail "a failed build: deployed"
expect_no_call "a failed build" "fly (apps|storage|deploy)"
[ ! -e "$app/fly.toml" ] || fail "a failed build: wrote fly.toml"

deploy --name shop --region gru --org acme || fail "a first deploy"
expect_call "a first deploy" "^fly apps create shop --org acme$"
expect_call "a first deploy" "^npx .* set-locations shop-data-[0-9a-f]{8} --locations gru as tid_x tsec_x$"
expect_call "a first deploy" "^fly deploy .*/dist --config .*/fly.toml --ha=false$"
expect_output "a first deploy" "Running at https://shop.fly.dev/"
grep -qE '^MARCEL_AUTH_SECRET=[A-Za-z0-9+/]{43}=$' "$FLY_IMPORTED" || fail "a first deploy: bad auth secret"
! grep -q "tsec_x" "$fixture_root/output" || fail "a first deploy: printed the bucket's key"
! grep -q "@" "$app/fly.toml" || fail "a first deploy: left a placeholder in fly.toml"

NEEDS_ADMIN=true deploy || fail "a second deploy"
expect_no_call "a second deploy" "fly (apps|storage)|npx"
expect_call "a second deploy" "^fly deploy"
expect_output "a second deploy" "marcel deploy --admin EMAIL"
! deploy --name other || fail "another name: deployed"
expect_output "another name" "already says where this app runs"

NEEDS_ADMIN=true deploy --admin ana@example.com || fail "a first administrator"
token="$(sed -n 's/^MARCEL_BOOTSTRAP_TOKEN=//p' "$FLY_IMPORTED")"
password="$(sed -n 's/^Administrator: ana@example.com, password \([^ ]*\) .*/\1/p' "$fixture_root/output")"
[ -n "$token" ] && [ -n "$password" ] || fail "a first administrator: no token or password"
[ "$(cat "$BOOTSTRAP_BODY")" = "{\"token\":\"$token\",\"email\":\"ana@example.com\",\"password\":\"$password\"}" ] \
  || fail "a first administrator: sent another body"
deploy --admin ana@example.com || fail "an unneeded administrator"
expect_no_call "an unneeded administrator" "/bootstrap$"

new_app
! STORAGE_FAILS=1 deploy --name shop || fail "a refused bucket: deployed"
expect_output "a refused bucket" "accept the terms"
deploy || fail "a retry after a refused bucket"
expect_no_call "a retry after a refused bucket" "fly apps"

new_app
! LOCATION_FAILS=1 deploy --name shop || fail "a bucket without a location: deployed"
expect_no_call "a bucket without a location" "fly deploy"
! deploy || fail "a half-made app: deployed"
expect_output "a half-made app" "To start over: fly storage destroy shop-data-"
expect_no_call "a half-made app" "fly deploy"
