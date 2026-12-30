#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
USAGE="usage: marcel deploy --to cloud [--workspace PATH] [--name NAME]
       marcel deploy [--to fly] [--workspace PATH] [--name NAME] [--region REGION] [--org ORG] [--admin EMAIL] [--accept-tigris-terms] [--local-only]"
die() { echo "marcel deploy: $*" >&2; exit 1; }
step() { echo "[deploy] $*"; }

WORKSPACE="."
TARGET=""
NAME=""
REGION=""
ORG=""
ADMIN=""
ACCEPTS_TERMS=""
LOCAL_ONLY=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --accept-tigris-terms) ACCEPTS_TERMS=1; shift; continue ;;
    --local-only) LOCAL_ONLY=1; shift; continue ;;
  esac
  [ "$#" -ge 2 ] && [ -n "$2" ] || die "$USAGE"
  case "$1" in
    --to) TARGET="$2" ;;
    --workspace) WORKSPACE="$2" ;;
    --name) NAME="$2" ;;
    --region) REGION="$2" ;;
    --org) ORG="$2" ;;
    --admin) ADMIN="$2" ;;
    *) die "$USAGE" ;;
  esac
  shift 2
done

[ -f "$WORKSPACE/project.scala" ] || die "$WORKSPACE is not a Marcel app"
WORKSPACE="$(cd "$WORKSPACE" && pwd)"
CONFIG="$WORKSPACE/fly.toml"

if [ -z "$TARGET" ] && [ -f "$WORKSPACE/marcel-cloud.json" ]; then
  [ ! -f "$CONFIG" ] || die "this app is on Marcel Cloud and on your Fly account; add --to cloud or --to fly"
  TARGET=cloud
fi
case "${TARGET:-fly}" in
  fly) ;;
  cloud)
    [ -z "$REGION$ORG$ADMIN$ACCEPTS_TERMS$LOCAL_ONLY" ] \
      || die "--to cloud takes only --workspace and --name; your account is the first administrator"
    exec bash "$ROOT/infra/app-sdk/deploy-to-cloud.sh" "$WORKSPACE" "$NAME" ;;
  *) die "--to takes cloud or fly, not $TARGET" ;;
esac

random_suffix() { od -An -N4 -tx1 /dev/urandom | tr -d ' \n'; }
config_value() { sed -n "s/^[[:space:]]*$1[[:space:]]*=[[:space:]]*[\"']\([^\"']*\)[\"'].*/\1/p" "$CONFIG" | head -n 1; }

# These values go into TOML and JSON, so nothing here may need escaping.
[[ "$ADMIN" =~ ^([A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+)?$ ]] || die "--admin needs an email address"
WAKE_EVERY=""
# Pinned, because every Machine of an app receives the app's secrets.
WAKER_IMAGE="curlimages/curl:8.24.0@sha256:7e4453d5b75226300a567e6b7b865d8c0da503d1550bbf5cd57849d69c8d9d4c"

if [ -f "$CONFIG" ]; then
  APP="$(config_value app)"
  BUCKET="$(config_value MARCEL_S3_EVENT_LOG_BUCKET)"
  URL="$(config_value MARCEL_APP_PUBLIC_URL)"
  WAKE_EVERY="$(config_value MARCEL_WAKE_EVERY)"
  CONFIG_REGION="$(config_value primary_region)"
  [ -n "$APP" ] && [ -n "$CONFIG_REGION" ] && [ -n "$BUCKET" ] && [ -n "$URL" ] \
    || die "$CONFIG needs app, primary_region, MARCEL_S3_EVENT_LOG_BUCKET and MARCEL_APP_PUBLIC_URL"
  [ "${NAME:-$APP}" = "$APP" ] || die "$CONFIG says this app is $APP, not $NAME"
  [ "${REGION:-$CONFIG_REGION}" = "$CONFIG_REGION" ] \
    || die "$CONFIG says this app runs in $CONFIG_REGION, not $REGION"
  case "$WAKE_EVERY" in
    "" | off | hourly | daily | weekly | monthly) ;;
    *) die "MARCEL_WAKE_EVERY in $CONFIG must be hourly, daily, weekly, monthly or off, not $WAKE_EVERY" ;;
  esac
  REGION="$CONFIG_REGION"
else
  [[ "$NAME" =~ ^[a-z0-9]([a-z0-9-]*[a-z0-9])?$ ]] \
    || die "the first deploy needs --name, with lowercase letters, digits and hyphens"
  : "${REGION:=iad}"
  APP="$NAME"
  # Bucket names are shared by every Tigris customer.
  BUCKET="$NAME-data-$(random_suffix)"
  URL="https://$NAME.fly.dev/"
fi

for tool in fly curl ${LOCAL_ONLY:+docker}; do
  command -v "$tool" >/dev/null || die "$tool is not installed"
done
fly auth whoami >/dev/null || die "sign in to Fly first: fly auth login"

SECRETS=""
[ ! -f "$CONFIG" ] || SECRETS="$(fly secrets list --app "$APP" --json)" \
  || die "could not read the secrets of $APP"
has_secret() { grep -q "\"$1\"" <<<"$SECRETS"; }

has_crons() { tr -d '[:space:]' < "$WORKSPACE/dist/schema.json" | grep -qF '"crons":[{'; }

# false is Fly's older spelling of "off".
is_always_on() {
  grep -qE "^[[:space:]]*auto_stop_machines[[:space:]]*=[[:space:]]*(false|[\"']off[\"'])" "$CONFIG"
}

has_volume() { grep -qE '^[[:space:]]*\[\[?[[:space:]]*mounts' "$CONFIG"; }

# An older framework answers 404, and one that can hand the app over 401.
can_hand_over() {
  [ "$(curl -s --retry 3 --max-time 60 -o /dev/null -w '%{http_code}' -H 'Authorization: Bearer none' \
    "https://$APP.fly.dev/__marcel/admin/handoff")" = 401 ]
}

# Fly cannot suspend a Machine that has a schedule, so another one has it.
update_waker() {
  local schedule="${WAKE_EVERY:-hourly}" machines old_waker_ids name id
  if ! has_crons || is_always_on; then schedule=off; fi
  machines="$(fly machine list --app "$APP" --json)" || return 1
  old_waker_ids="$(tr -d '[:space:]' <<<"$machines" \
    | grep -oE "\"id\":\"[0-9a-z]+\",\"name\":\"cron-waker-[0-9a-f]{8}\"" | cut -d'"' -f4)" || true
  if [ "$schedule" != off ]; then
    step "waking the app for its crons: $schedule"
    # The old waker keeps its name until it is destroyed below.
    name="cron-waker-$(random_suffix)"
    # The fly.dev address skips any CDN, which could answer for the app.
    fly machine run "$WAKER_IMAGE" --app "$APP" --region "$REGION" --name "$name" \
      --schedule "$schedule" --restart no --vm-size shared-cpu-1x --vm-memory 256 --detach -- \
      sh -c "$(cat "$ROOT/infra/app-sdk/cron-waker.sh")" cron-waker \
      "https://$APP.fly.dev/__marcel/next-job" || return 1
  fi
  for id in $old_waker_ids; do fly machine destroy "$id" --app "$APP" --force || return 1; done
}

# The user's own AWS settings would override the bucket's keys.
tigris() {
  env -u AWS_PROFILE -u AWS_SESSION_TOKEN -u AWS_ENDPOINT_URL_S3 \
    npm_config_ignore_scripts=true npx --yes @tigrisdata/cli@3.21.1 "$@"
}

START_OVER="To start over, which deletes the app and its bucket:
  fly storage destroy $BUCKET
  fly apps destroy $APP
Then delete $CONFIG and deploy again with --name."

# The auth secret is set last, so it marks a finished setup.
NEEDS_SETUP=""
has_secret MARCEL_AUTH_SECRET || NEEDS_SETUP=1
if [ -n "$NEEDS_SETUP" ]; then
  ! has_secret AWS_ACCESS_KEY_ID || die "$APP has a bucket, but no MARCEL_AUTH_SECRET.
If it never ran, an earlier deploy stopped halfway. $START_OVER
If it has data, set a new secret, which signs everyone out, and deploy again:
  fly secrets set --app $APP MARCEL_AUTH_SECRET=\"\$(openssl rand -base64 32)\""

  # These are the only regions where Tigris keeps a bucket in one place.
  [[ "$REGION" =~ ^(ams|fra|gru|iad|jnb|lhr|nrt|ord|sin|sjc|syd)$ ]] \
    || die "the region must be one of ams, fra, gru, iad, jnb, lhr, nrt, ord, sin, sjc and syd, not $REGION"
  command -v npx >/dev/null || die "npx is not installed"
  [[ "$(node --version)" =~ ^v([0-9]+)\.([0-9]+) ]] || die "node does not run"
  [ "$((BASH_REMATCH[1] * 1000 + BASH_REMATCH[2]))" -ge 20019 ] || die "Node 20.19 or newer is needed"
  tigris --version >/dev/null || die "could not get the Tigris command line tool from npm"
fi

# Build before creating anything that costs money.
bash "$ROOT/infra/app-sdk/build-image.sh" --workspace "$WORKSPACE"

if [ ! -f "$CONFIG" ]; then
  step "creating the Fly app $APP"
  fly apps create "$APP" ${ORG:+--org "$ORG"} || die "could not create the Fly app $APP.
If it is yours, left by a first deploy that stopped before it wrote $CONFIG, delete it and deploy again:
  fly apps destroy $APP"
  sed -e "s/@APP@/$APP/g" -e "s/@REGION@/$REGION/g" -e "s/@BUCKET@/$BUCKET/g" \
    "$ROOT/infra/app-image/fly.toml" > "$CONFIG"
fi

if [ -n "$NEEDS_SETUP" ]; then
  step "creating the bucket $BUCKET"
  # Captured because it prints the bucket's keys, and only this once.
  BUCKET_CREDENTIALS_OUTPUT="$(fly storage create --app "$APP" --name "$BUCKET" ${ACCEPTS_TERMS:+--yes} 2>&1)" \
    || die "could not create the bucket:
$(grep -v SECRET <<<"$BUCKET_CREDENTIALS_OUTPUT")
If Fly asks you to agree to Tigris's terms, read them, then run the same deploy again with --accept-tigris-terms"
  bucket_credential() { sed -n "s/^.*$1[: =]*\([^[:space:]]*\).*$/\1/p" <<<"$BUCKET_CREDENTIALS_OUTPUT" | head -n 1; }
  ACCESS_KEY="$(bucket_credential AWS_ACCESS_KEY_ID)"
  SECRET_KEY="$(bucket_credential AWS_SECRET_ACCESS_KEY)"
  [ -n "$ACCESS_KEY" ] && [ -n "$SECRET_KEY" ] \
    || die "fly did not print the bucket's keys. $START_OVER"

  # In one region the lease stays consistent wherever the Machine runs.
  step "keeping the bucket in $REGION"
  ATTEMPT=1
  until AWS_ACCESS_KEY_ID="$ACCESS_KEY" AWS_SECRET_ACCESS_KEY="$SECRET_KEY" \
    tigris buckets set-locations "$BUCKET" --locations "$REGION"; do
    [ "$ATTEMPT" -lt 3 ] || die "could not set the bucket's location. $START_OVER"
    ATTEMPT=$((ATTEMPT + 1))
    sleep 2
  done

  echo "MARCEL_AUTH_SECRET=$(head -c 32 /dev/urandom | base64)" \
    | fly secrets import --app "$APP" --stage
fi

if [ -n "$ADMIN" ]; then
  BOOTSTRAP_TOKEN="$(od -An -N32 -tx1 /dev/urandom | tr -d ' \n')"
  echo "MARCEL_BOOTSTRAP_TOKEN=$BOOTSTRAP_TOKEN" | fly secrets import --app "$APP" --stage
  trap 'fly secrets unset MARCEL_BOOTSTRAP_TOKEN --app "$APP" --stage >/dev/null \
    || echo "marcel deploy: remove it yourself: fly secrets unset MARCEL_BOOTSTRAP_TOKEN --app $APP" >&2' EXIT
fi

# Fly refuses blue-green for a Machine that has a volume.
BLUE_GREEN=""
if [ -z "$NEEDS_SETUP$(config_value strategy)" ] && ! has_volume && can_hand_over; then BLUE_GREEN=1; fi

step "sending the app to Fly${BLUE_GREEN:+; the running one answers until the new one is ready}"
# A new Machine can need minutes to prepare a large database.
if ! fly deploy "$WORKSPACE/dist" --app "$APP" --config "$CONFIG" --ha=false \
  ${BLUE_GREEN:+--strategy bluegreen --wait-timeout 10m} ${LOCAL_ONLY:+--local-only}; then
  [ -z "$LOCAL_ONLY" ] || die "fly deploy failed"
  die "fly deploy failed; if Fly's builder is the cause, use your own Docker: marcel deploy --local-only${ADMIN:+ --admin $ADMIN}"
fi

step "waiting for $URL"
curl -fsS --retry 60 --retry-delay 2 --retry-all-errors --max-time 60 -o /dev/null "$URL" \
  2>/dev/null || die "$URL does not answer; see: fly logs --app $APP"

WAKER_FAILURE=""
update_waker || WAKER_FAILURE="
Its crons may not wake it. Run the same deploy again."

STATUS="$(curl -fsS --max-time 60 "${URL%/}/__marcel/auth/bootstrap-status")" \
  || die "$URL answers, but could not say whether it has an administrator$WAKER_FAILURE"
status_is_true() { grep -q "\"$1\" *: *true" <<<"$STATUS"; }

unknown_administrator() {
  die "the app is running, but it is unknown whether $ADMIN is its administrator.
Run this again: marcel deploy --admin $ADMIN$WAKER_FAILURE"
}
# The HTTP status follows the body, after a space; 000 means no answer.
send_administrator() {
  ANSWER="$(printf '{"token":"%s","email":"%s"}' "$BOOTSTRAP_TOKEN" "$ADMIN" \
    | curl -sS --max-time 60 -w ' %{http_code}' -H 'Content-Type: application/json' \
      --data-binary @- "${URL%/}/__marcel/auth/$1")" || true
  case "${ANSWER##* }" in
    2??) ;;
    4??) die "the app is running, but refused the administrator: ${ANSWER% *}$WAKER_FAILURE" ;;
    *) unknown_administrator ;;
  esac
}

ADMIN_LINK=""
NOTHING_ADDED="The app needs no first administrator, so this run did not add $ADMIN."
if [ -z "$ADMIN" ]; then
  ! status_is_true needsFirstAdmin \
    || echo "This app has no administrator. Before you sign up in it, run: marcel deploy --admin EMAIL"
elif status_is_true emailEnabled; then
  send_administrator administrator-link
  OUTCOME="$(sed -nE 's/.*"administrator" *: *"([^"]*)".*/\1/p' <<<"$ANSWER")"
  LINK="$(sed -nE 's/.*"link" *: *(null|"[^"]+").*/\1/p' <<<"$ANSWER")"
  case "$OUTCOME $LINK" in
    'awaiting_password "'*) ADMIN_LINK="$(tr -d '"' <<<"$LINK")" ;;
    "added null") echo "Administrator: $ADMIN" ;;
    "not_needed null") echo "$NOTHING_ADDED" ;;
    *) unknown_administrator ;;
  esac
elif status_is_true needsFirstAdmin; then
  send_administrator bootstrap
  echo "Administrator: $ADMIN"
else
  echo "$NOTHING_ADDED"
fi
[ -z "$ADMIN_LINK" ] || echo "Create the administrator account, $ADMIN, by choosing its password:

    $ADMIN_LINK

The link works once, for an hour. If it expires, get another: marcel deploy --admin $ADMIN"
[ -z "$WAKER_FAILURE" ] || die "the app is running, but the deploy is not complete.$WAKER_FAILURE"
echo "Running at $URL"
