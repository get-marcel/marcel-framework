#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
USAGE="usage: marcel deploy [--workspace PATH] [--name NAME] [--region REGION] [--org ORG] [--admin EMAIL]"
TIGRIS_CLI="@tigrisdata/cli@3.21.1"
die() { echo "marcel deploy: $*" >&2; exit 1; }
step() { echo "[deploy] $*"; }

WORKSPACE="."
NAME=""
REGION=""
ORG=""
ADMIN=""
while [ "$#" -gt 0 ]; do
  [ "$#" -ge 2 ] && [ -n "$2" ] || die "$USAGE"
  case "$1" in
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

# These values go into TOML and JSON, so nothing here may need escaping.
[[ "$ADMIN" =~ ^([A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+)?$ ]] || die "--admin needs an email address"
if [ -f "$CONFIG" ]; then
  [ -z "$NAME$REGION$ORG" ] \
    || die "$CONFIG already says where this app runs; leave out --name, --region and --org"
else
  [[ "$NAME" =~ ^[a-z0-9]([a-z0-9-]*[a-z0-9])?$ ]] \
    || die "the first deploy needs --name, with lowercase letters, digits and hyphens"
  : "${REGION:=iad}"
  [[ "$REGION" =~ ^[a-z]{3}$ ]] || die "--region needs a Fly region code, such as iad"
fi

for tool in fly curl npx; do
  command -v "$tool" >/dev/null || die "$tool is not installed"
done
fly auth whoami >/dev/null || die "sign in to Fly first: fly auth login"

# Prints the value of `KEY = "value"` in the app's fly.toml.
setting() { sed -n "s/^[[:space:]]*$1[[:space:]]*=[[:space:]]*[\"']\([^\"']*\)[\"'].*/\1/p" "$CONFIG" | head -n 1; }

# Build before creating anything that costs money.
bash "$ROOT/infra/app-sdk/build-image.sh" --workspace "$WORKSPACE"

if [ ! -f "$CONFIG" ]; then
  step "creating the Fly app $NAME"
  fly apps create "$NAME" ${ORG:+--org "$ORG"}
  # Bucket names are shared by every Tigris customer.
  BUCKET="$NAME-data-$(od -An -N4 -tx1 /dev/urandom | tr -d ' \n')"
  sed -e "s/@APP@/$NAME/g" -e "s/@REGION@/$REGION/g" -e "s/@BUCKET@/$BUCKET/g" \
    "$ROOT/infra/app-image/fly.toml" > "$CONFIG"
fi

APP="$(setting app)"
REGION="$(setting primary_region)"
BUCKET="$(setting MARCEL_S3_EVENT_LOG_BUCKET)"
URL="$(setting MARCEL_APP_PUBLIC_URL)"
[ -n "$APP" ] && [ -n "$REGION" ] && [ -n "$BUCKET" ] && [ -n "$URL" ] \
  || die "$CONFIG needs app, primary_region, MARCEL_S3_EVENT_LOG_BUCKET and MARCEL_APP_PUBLIC_URL"

SECRETS="$(fly secrets list --app "$APP" --json)" || die "could not read the secrets of $APP"
has_secret() { grep -q "\"$1\"" <<<"$SECRETS"; }

# The auth secret is set last, so it marks a finished setup.
if ! has_secret MARCEL_AUTH_SECRET; then
  START_OVER="Nothing is saved in $APP yet. To start over: fly storage destroy $BUCKET;
fly apps destroy $APP; delete $CONFIG; then deploy again with --name."
  ! has_secret AWS_ACCESS_KEY_ID || die "an earlier deploy stopped halfway. $START_OVER"

  step "creating the bucket $BUCKET"
  # Captured because it prints the bucket's keys, and only this once.
  CREATED="$(fly storage create --app "$APP" --name "$BUCKET" 2>&1)" \
    || die "could not create the bucket:"$'\n'"$(grep -v SECRET <<<"$CREATED")"$'\n'"If Fly asks you to accept Tigris's terms, run this once yourself, then deploy again: fly storage create"
  key() { sed -n "s/^.*$1[: =]*\([^[:space:]]*\).*$/\1/p" <<<"$CREATED" | head -n 1; }
  ACCESS_KEY="$(key AWS_ACCESS_KEY_ID)"
  SECRET_KEY="$(key AWS_SECRET_ACCESS_KEY)"
  [ -n "$ACCESS_KEY" ] && [ -n "$SECRET_KEY" ] \
    || die "fly did not print the bucket's keys. $START_OVER"

  # In one region the lease stays consistent wherever the Machine runs.
  step "keeping the bucket in $REGION"
  AWS_ACCESS_KEY_ID="$ACCESS_KEY" AWS_SECRET_ACCESS_KEY="$SECRET_KEY" \
    npx --yes "$TIGRIS_CLI" buckets set-locations "$BUCKET" --locations "$REGION" \
    || die "could not set the bucket's location. $START_OVER"

  echo "MARCEL_AUTH_SECRET=$(head -c 32 /dev/urandom | base64)" \
    | fly secrets import --app "$APP" --stage
fi

if [ -n "$ADMIN" ]; then
  BOOTSTRAP_TOKEN="$(od -An -N32 -tx1 /dev/urandom | tr -d ' \n')"
  echo "MARCEL_BOOTSTRAP_TOKEN=$BOOTSTRAP_TOKEN" | fly secrets import --app "$APP" --stage
fi

step "sending the app to Fly"
fly deploy "$WORKSPACE/dist" --config "$CONFIG" --ha=false

step "waiting for $URL"
curl -fsS --retry 60 --retry-delay 2 --retry-all-errors --max-time 60 -o /dev/null "$URL" \
  2>/dev/null || die "$URL does not answer; see: fly logs --app $APP"

STATUS="$(curl -fsS --max-time 60 "${URL%/}/__marcel/auth/bootstrap-status")" \
  || die "$URL answers, but could not say whether it has an administrator"
NEEDS_ADMIN=""
! grep -q '"needsFirstAdmin" *: *true' <<<"$STATUS" || NEEDS_ADMIN=1

if [ -n "$NEEDS_ADMIN" ] && [ -n "$ADMIN" ]; then
  PASSWORD="$(head -c 18 /dev/urandom | base64)"
  ANSWER="$(printf '{"token":"%s","email":"%s","password":"%s"}' \
    "$BOOTSTRAP_TOKEN" "$ADMIN" "$PASSWORD" \
    | curl -sS --fail-with-body --max-time 60 -H 'Content-Type: application/json' \
      --data-binary @- "${URL%/}/__marcel/auth/bootstrap")" \
    || die "the app is running, but refused the administrator: $ANSWER"
  echo "Administrator: $ADMIN, password $PASSWORD (shown only now)"
elif [ -n "$NEEDS_ADMIN" ]; then
  echo "This app needs an administrator before anyone can enter: marcel deploy --admin EMAIL"
elif [ -n "$ADMIN" ]; then
  echo "The app needs no first administrator, so $ADMIN was not added."
fi
echo "Running at $URL"
