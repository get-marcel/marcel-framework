#!/usr/bin/env bash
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
cp "$repository_root/infra/app-sdk/deploy.sh" "$repository_root/infra/app-sdk/deploy-to-cloud.sh" "$sdk/infra/app-sdk/"
cp "$repository_root/infra/app-image/fly.toml" "$sdk/infra/app-image/"
cat > "$sdk/infra/app-sdk/build-image.sh" <<'EOS'
echo build >> "$CALLS"
[ -z "${BUILD_FAILS:-}" ]
EOS

cat > "$fixture_root/bin/fly" <<'EOS'
#!/usr/bin/env bash
echo "fly $*" >> "$CALLS"
refuse() { echo "Error: $1" >&2; exit 1; }
case "$1 $2" in
  "apps create")
    [ ! -e "$FLY/app" ] || refuse "Name has already been taken"
    touch "$FLY/app" ;;
  "deploy "*) [ -z "${DEPLOY_FAILS:-}" ] || refuse "ensure depot builder failed" ;;
  "secrets list") sed 's/.*/{"name": "&"}/' "$FLY/secrets" ;;
  "secrets import") tee -a "$FLY/imported" | cut -d= -f1 >> "$FLY/secrets" ;;
  "secrets unset")
    grep -vx "$3" "$FLY/secrets" > "$FLY/kept" || true
    mv "$FLY/kept" "$FLY/secrets" ;;
  "storage create")
    [ -e "$FLY/terms" ] || [[ " $* " = *" --yes "* ]] || refuse "To agree, the --yes flag must be specified"
    [ ! -e "$FLY/bucket" ] || refuse "A Tigris bucket already exists for app"
    touch "$FLY/bucket"
    printf 'AWS_ACCESS_KEY_ID\nAWS_SECRET_ACCESS_KEY\n' >> "$FLY/secrets"
    printf 'Your project is ready.\nAWS_ACCESS_KEY_ID: tid_x\nAWS_SECRET_ACCESS_KEY: tsec_x\n' ;;
esac
EOS
cat > "$fixture_root/bin/node" <<'EOS'
#!/usr/bin/env bash
echo "${NODE_VERSION:-v20.19.0}"
EOS
cat > "$fixture_root/bin/npx" <<'EOS'
#!/usr/bin/env bash
[ "$npm_config_ignore_scripts" = true ] || exit 1
echo "npx $* as ${AWS_PROFILE:-}${AWS_SESSION_TOKEN:-}${AWS_ACCESS_KEY_ID:-} ${AWS_SECRET_ACCESS_KEY:-}" >> "$CALLS"
case "$*" in
  *--version) [ -z "${NPM_FAILS:-}" ] ;;
  *) [ "$(grep -c set-locations "$CALLS")" -gt "${LOCATION_FAILURES:-0}" ] ;;
esac
EOS
printf '#!/usr/bin/env bash\n' > "$fixture_root/bin/sleep"
cat > "$fixture_root/bin/curl" <<'EOS'
#!/usr/bin/env bash
url="${!#}"
echo "curl $url" >> "$CALLS"
case "$url" in
  */bootstrap-status)
    echo "{\"needsFirstAdmin\":${NEEDS_ADMIN:-false},\"emailEnabled\":${EMAIL_ENABLED:-true}}" ;;
  */bootstrap)
    cat > "$BOOTSTRAP_BODY"
    printf '%s' "${BOOTSTRAP_ANSWER:-ok 200}"
    [ "${BOOTSTRAP_ANSWER:-}" != " 000" ] || exit 28 ;;
esac
EOS
chmod +x "$fixture_root"/bin/*
export PATH="$fixture_root/bin:$PATH" CALLS="$fixture_root/calls"
export FLY="$fixture_root/fly account" AWS_PROFILE=other AWS_SESSION_TOKEN=other
export BOOTSTRAP_BODY="$fixture_root/bootstrap"
app="$fixture_root/my app"

new_app() {
  rm -rf "$app" "$FLY"
  mkdir "$app" "$FLY"
  touch "$app/project.scala" "$FLY/secrets" "$FLY/imported" "$FLY/terms"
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
! deploy --name shop --region cdg || fail "a region Tigris lacks: deployed"
expect_output "a region Tigris lacks" "the region must be one of ams, fra,"
! NODE_VERSION=v20.18.3 deploy --name shop || fail "an old Node: deployed"
expect_output "an old Node" "Node 20.19 or newer"
! NPM_FAILS=1 deploy --name shop || fail "no Tigris CLI: deployed"
expect_output "no Tigris CLI" "could not get the Tigris command line tool"
expect_no_call "no Tigris CLI" "^build|fly (apps|storage|deploy)"

mkdir "$fixture_root/no docker"
for tool in bash env dirname sed head od tr; do
  ln -s "$(command -v "$tool")" "$fixture_root/no docker/$tool"
done
! PATH="$fixture_root/bin:$fixture_root/no docker" deploy --name shop --local-only || fail "no Docker: deployed"
expect_output "no Docker" "docker is not installed"
expect_no_call "no Docker" "^build|fly"
printf '#!/usr/bin/env bash\n' > "$fixture_root/bin/docker"
chmod +x "$fixture_root/bin/docker"

! BUILD_FAILS=1 deploy --name shop || fail "a failed build: deployed"
expect_call "a failed build" "^build$"
expect_no_call "a failed build" "fly (apps|storage|deploy)"
[ ! -e "$app/fly.toml" ] || fail "a failed build: wrote fly.toml"

LOCATION_FAILURES=2 deploy --name shop --region gru --org acme || fail "a first deploy"
expect_no_call "a first deploy" "fly storage create .*--yes"
expect_call "a first deploy" "^fly apps create shop --org acme$"
expect_call "a first deploy" "^npx .* set-locations shop-data-[0-9a-f]{8} --locations gru as tid_x tsec_x$"
expect_call "a first deploy" "^fly deploy .*/dist --app shop --config .*/fly.toml --ha=false$"
expect_output "a first deploy" "Running at https://shop.fly.dev/"
grep -qE '^MARCEL_AUTH_SECRET=[A-Za-z0-9+/]{43}=$' "$FLY/imported" || fail "a first deploy: bad auth secret"
! grep -q "tsec_x" "$fixture_root/output" || fail "a first deploy: printed the bucket's key"
! grep -qE "@[A-Z]+@" "$app/fly.toml" || fail "a first deploy: left a placeholder in fly.toml"

NEEDS_ADMIN=true deploy || fail "a second deploy"
expect_no_call "a second deploy" "fly (apps|storage)|npx"
expect_call "a second deploy" "^fly deploy"
expect_output "a second deploy" "marcel deploy --admin EMAIL"
deploy --name shop --region gru --org acme || fail "the first command again"
expect_no_call "the first command again" "fly (apps|storage)|npx"
! deploy --name other || fail "another name: deployed"
expect_output "another name" "says this app is shop, not other"
! deploy --region iad || fail "another region: deployed"
expect_output "another region" "says this app runs in gru, not iad"

deploy --local-only || fail "a local build"
expect_call "a local build" "^fly deploy .* --local-only$"
last_line() { tail -n 1 "$fixture_root/output"; }
! DEPLOY_FAILS=1 deploy --admin ana@example.com || fail "a failed Fly build: succeeded"
[[ "$(last_line)" = *": marcel deploy --local-only --admin ana@example.com" ]] || fail "a failed Fly build: last line"
expect_no_call "a failed Fly build" "^curl"
! DEPLOY_FAILS=1 deploy --local-only || fail "a failed local build: succeeded"
[ "$(last_line)" = "marcel deploy: fly deploy failed" ] || fail "a failed local build: last line"

bootstrap_token() { sed -n 's/^MARCEL_BOOTSTRAP_TOKEN=//p' "$FLY/imported" | tail -n 1; }
printed_password() { sed -n 's/^Password, .*: \([^ ]*\)$/\1/p' "$fixture_root/output"; }
expect_token_removed() { ! grep -q MARCEL_BOOTSTRAP_TOKEN "$FLY/secrets" || fail "$1: left the token in the app"; }

NEEDS_ADMIN=true deploy --admin ana@example.com || fail "a first administrator"
expect_output "a first administrator" "Administrator: ana@example.com"
[ -n "$(bootstrap_token)" ] && [ -n "$(printed_password)" ] || fail "a first administrator: no token or password"
[ "$(cat "$BOOTSTRAP_BODY")" = "{\"token\":\"$(bootstrap_token)\",\"email\":\"ana@example.com\",\"password\":\"$(printed_password)\"}" ] \
  || fail "a first administrator: sent another body"
expect_call "a first administrator" "^fly secrets unset MARCEL_BOOTSTRAP_TOKEN --app shop --stage$"
expect_token_removed "a first administrator"

NEEDS_ADMIN=true EMAIL_ENABLED=false deploy --admin ana@example.com || fail "no email sign-in"
expect_output "no email sign-in" "Administrator: ana@example.com"
[ -z "$(printed_password)" ] || fail "no email sign-in: printed a password"
[ "$(cat "$BOOTSTRAP_BODY")" = "{\"token\":\"$(bootstrap_token)\",\"email\":\"ana@example.com\"}" ] \
  || fail "no email sign-in: sent another body"

! NEEDS_ADMIN=true BOOTSTRAP_ANSWER='{"error":"NO_LOGIN_METHOD"} 422' deploy --admin ana@example.com \
  || fail "a refused administrator: succeeded"
expect_output "a refused administrator" 'refused the administrator: {"error":"NO_LOGIN_METHOD"}'
[ -z "$(printed_password)" ] || fail "a refused administrator: printed a password"
expect_token_removed "a refused administrator"

for answer in " 000" "Bad Gateway 502"; do
  ! NEEDS_ADMIN=true BOOTSTRAP_ANSWER="$answer" deploy --admin ana@example.com \
    || fail "a lost answer: succeeded"
  expect_output "a lost answer" "it is unknown whether ana@example.com is its administrator"
  grep -qF "\"password\":\"$(printed_password)\"" "$BOOTSTRAP_BODY" || fail "a lost answer: lost the password"
  expect_token_removed "a lost answer"
done

deploy --admin ana@example.com || fail "an unneeded administrator"
expect_no_call "an unneeded administrator" "/bootstrap$"
expect_token_removed "an unneeded administrator"

new_app
touch "$FLY/app"
! deploy --name shop || fail "a taken name: deployed"
expect_output "a taken name" "fly apps destroy shop"
[ ! -e "$app/fly.toml" ] || fail "a taken name: wrote fly.toml"

new_app
rm "$FLY/terms"
! deploy --name shop --admin ana@example.com || fail "unaccepted terms: deployed"
expect_output "unaccepted terms" "the --yes flag must be specified"
expect_output "unaccepted terms" "again with --accept-tigris-terms"
deploy --accept-tigris-terms --name shop --admin ana@example.com || fail "accepted terms"
expect_no_call "accepted terms" "fly apps"
expect_output "accepted terms" "Running at https://shop.fly.dev/"

new_app
! LOCATION_FAILURES=3 deploy --name shop || fail "a bucket without a location: deployed"
expect_no_call "a bucket without a location" "fly deploy"
expect_output "a bucket without a location" "fly storage destroy shop-data-"
! deploy || fail "no auth secret: deployed"
expect_output "no auth secret" "If it never ran, an earlier deploy stopped halfway."
expect_output "no auth secret" "fly storage destroy shop-data-"
expect_output "no auth secret" 'fly secrets set --app shop MARCEL_AUTH_SECRET="$(openssl rand -base64 32)"'
expect_no_call "no auth secret" "^build|fly deploy"

# The CLI jar is a stand-in that records its call and the bundle's contents.
touch "$fixture_root/cli.jar"
export MARCEL_CLI_JAR="$fixture_root/cli.jar"
cat > "$fixture_root/bin/java" <<'EOS'
#!/usr/bin/env bash
while [ "$1" != -jar ]; do shift; done
shift 2
echo "marcel $*" >> "$CALLS"
[ "$2" != "${CLOUD_FAILS:-}" ] || exit 8
[ "$2" != publish ] || tar -tzf "${!#}" | sed 's/^/bundled /' >> "$CALLS"
EOS
chmod +x "$fixture_root/bin/java"

new_app
mkdir -p "$app/dist/web"
touch "$app/dist/app.jar" "$app/dist/Dockerfile" "$app/dist/web/index.html"
deploy --to cloud --name shop || fail "a cloud deploy"
[ "$(sed 's/ --bundle .*//' "$CALLS")" = "marcel cloud prepare --workspace $app --name shop
build
marcel cloud publish --workspace $app
bundled app.jar
bundled web/
bundled web/index.html" ] || fail "a cloud deploy: other steps"
! CLOUD_FAILS=prepare deploy --to cloud || fail "no sign-in: deployed"
expect_no_call "no sign-in" "^build$|publish"
! deploy --to cloud --admin ana@example.com || fail "a cloud deploy with a Fly option: deployed"
expect_output "a cloud deploy with a Fly option" "takes only --workspace and --name"
! deploy --to mars || fail "another target: deployed"

echo '{"app": "shop"}' > "$app/marcel-cloud.json"
deploy || fail "a second cloud deploy"
expect_call "a second cloud deploy" "^marcel cloud publish"
touch "$app/fly.toml"
! deploy || fail "two targets: deployed"
expect_output "two targets" "add --to cloud or --to fly"
