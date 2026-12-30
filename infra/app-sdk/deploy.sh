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
CURL_IMAGE="curlimages/curl:8.24.0@sha256:7e4453d5b75226300a567e6b7b865d8c0da503d1550bbf5cd57849d69c8d9d4c"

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
[ ! -f "$CONFIG" ] || SECRETS="$(fly secrets list --app "$APP" --json | tr -d '[:space:]')" \
  || die "could not read the secrets of $APP"
has_secret() { grep -q "\"$1\"" <<<"$SECRETS"; }
# A staged secret can differ from what the running Machine has.
is_secret_deployed() { grep -qE "\"name\":\"$1\"[^}]*\"status\":\"Deployed\"" <<<"$SECRETS"; }

has_crons() { tr -d '[:space:]' < "$WORKSPACE/dist/schema.json" | grep -qF '"crons":[{'; }

# false is Fly's older spelling of "off".
is_always_on() {
  grep -qE "^[[:space:]]*auto_stop_machines[[:space:]]*=[[:space:]]*(false|[\"']off[\"'])" "$CONFIG"
}

# Matches the parsed fly.toml, since TOML can say one thing in several ways.
fly_config_has() { grep -qE "$1" <<<"$FLY_CONFIG"; }
has_mount() { fly_config_has '"mounts":\[\{'; }

# Only the first match counts, so pass one object.
json_value() {
  local pattern="\"$1\":\"?([^\",}]*)"
  [[ ! "$2" =~ $pattern ]] || echo "${BASH_REMATCH[1]}"
}
required_value() {
  local value
  value="$(json_value "$1" "$2")"
  [ -n "$value" ] || die "fly did not say the $1 of $APP, which its next machine needs. Try: fly version upgrade"
  echo "$value"
}

running_groups() { grep -oE '"fly_process_group":"[^"]+"' <<<"$APP_MACHINES" | cut -d'"' -f4 | sort -u; }
# Fly calls the group "app" when fly.toml names none.
configured_groups() {
  local processes
  processes="$(grep -oE '"processes":\{("[^"]+":"([^"\\]|\\.)*",?)+' <<<"$FLY_CONFIG")" || { echo app; return; }
  grep -oE '"[^"]+":"([^"\\]|\\.)*"' <<<"$processes" | cut -d'"' -f2
}

# Prints nothing when the deploy need not stop the app.
why_app_stops() {
  local answer
  if ! fly_config_has '"((http|tcp)_)?checks":(\[\{|\{")'; then
    echo "$CONFIG has no health check, which Fly needs to start the new machine first; add [[http_service.checks]]"
  elif fly_config_has '"MARCEL_HOST":"([0-9.]+|localhost|(0*:)+0*1)"'; then
    echo "MARCEL_HOST in $CONFIG keeps the new machine from reaching the running one; remove that line"
  elif ! grep -qE '"name":"MARCEL_AUTH_SECRET"[^}]*"status":' <<<"$SECRETS"; then
    echo "fly did not say whether MARCEL_AUTH_SECRET changed; if the next deploy says this too, run: fly version upgrade"
  elif ! is_secret_deployed MARCEL_AUTH_SECRET; then
    echo "the running machine may have another MARCEL_AUTH_SECRET, and would refuse the new machine"
  elif has_mount && [ "$( (running_groups; configured_groups) | sort -u | wc -l)" -gt 1 ]; then
    echo "it has a volume and several process groups, in $CONFIG or in its machines, and only an app with one can get its next machine first"
  elif has_mount && [ -z "$(json_value MARCEL_S3_FILE_STORAGE_BUCKET "$APP_MACHINES")" ] \
    && ! is_secret_deployed MARCEL_S3_FILE_STORAGE_BUCKET; then
    echo "it keeps uploaded files on its own disk, and a copy would miss the last ones; copy them to a bucket and set MARCEL_S3_FILE_STORAGE_BUCKET in $CONFIG, and the deploy after that need not stop it"
  else
    # A start from zero takes about 15 s, so the retry finds the app awake.
    answer="$(curl -s --retry 3 --retry-delay 2 --retry-max-time 20 --max-time 15 -o /dev/null \
      -w '%{http_code}' -H 'Authorization: Bearer none' \
      "https://$APP.fly.dev/__marcel/admin/handoff")" || true
    case "$answer" in
      401) ;;
      404) echo "the running release cannot hand it over to a new machine; the next deploy need not stop it" ;;
      *) echo "it did not say whether it can go on meanwhile (HTTP $answer); see: fly logs --app $APP" ;;
    esac
  fi
}

# Callers rely on each line starting with the id and the name.
list_machines() {
  local machines
  machines="$(fly machine list --app "$APP" --json | tr -d '[:space:]')" || return 1
  awk '{ gsub(/[{]"id":"[0-9a-z]+","name":"/, "\n&"); print }' <<<"$machines" | sed -n '/^{/p'
}

# Fly cannot suspend a Machine that has a schedule, so another one has it.
update_waker() {
  local schedule="${WAKE_EVERY:-hourly}" machines old_waker_ids name id
  if ! has_crons || is_always_on; then schedule=off; fi
  machines="$(list_machines)" || return 1
  old_waker_ids="$(sed -nE 's/^\{"id":"([^"]+)","name":"cron-waker-[0-9a-f]{8}".*/\1/p' <<<"$machines")"
  if [ "$schedule" != off ]; then
    step "waking the app for its crons: $schedule"
    # The old waker keeps its name until it is destroyed below.
    name="cron-waker-$(random_suffix)"
    # The fly.dev address skips any CDN, which could answer for the app.
    fly machine run "$CURL_IMAGE" --app "$APP" --region "$REGION" --name "$name" \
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

read_volume_id() { tr -d '[:space:]' | grep -oE '"id":"vol_[^"]+"' | cut -d'"' -f4; }
list_volumes() { fly volumes list --app "$APP" --json | tr -d '[:space:]'; }
unattached_volume_ids() {
  grep -oE '"id":"vol_[^"]+"[^{}]*"attached_machine_id":(null|"")' <<<"$1" | cut -d'"' -f4
}

find_new_machine_id() {
  local machines
  machines="$(list_machines)" || return 1
  grep -F "\"volume\":\"$NEW_VOLUME_ID\"" <<<"$machines" | cut -d'"' -f4
}

# The last deploy can leave the volume that its copy still read.
delete_left_volume() {
  local volume_id
  volume_id="$(json_value marcel_previous_volume "$APP_MACHINES")"
  ! grep -qxF "${volume_id:-none}" <<<"$(unattached_volume_ids "$VOLUMES_BEFORE_DEPLOY")" \
    || delete_volume "$volume_id" \
    || step "an earlier deploy left a volume. Destroy it yourself: fly volumes destroy $volume_id --app $APP"
}

# Fly has no blue-green for an app with a volume.
create_next_machine() {
  local mount source destination size region group cpu_kind cpus memory guest
  mount="$(grep -oE '"mounts":\[\{[^}]*' <<<"$FLY_CONFIG")"
  source="$(required_value source "$mount")"
  destination="$(required_value destination "$mount")"
  region="$(required_value region "$APP_MACHINES")"
  group="$(required_value fly_process_group "$APP_MACHINES")"
  cpu_kind="$(required_value cpu_kind "$APP_MACHINES")"
  cpus="$(required_value cpus "$APP_MACHINES")"
  memory="$(required_value memory_mb "$APP_MACHINES")"
  guest=(--vm-cpu-kind "$cpu_kind" --vm-cpus "$cpus" --vm-memory "$memory")
  if [ -n "$OLD_VOLUME_ID" ]; then
    step "copying the volume $OLD_VOLUME_ID"
    NEW_VOLUME_ID="$(fly volumes fork "$OLD_VOLUME_ID" --app "$APP" --name "$source" --require-unique-zone=false --json \
      | read_volume_id)" || die "could not copy the volume of $APP. If this goes on, $FALLBACK_HINT"
  else
    size="$(json_value initial_size "$mount")"
    [[ "${size:=1}" =~ ^([0-9]+)([gG][bB])?$ ]] || die "write initial_size in $CONFIG in gigabytes, such as \"3gb\""
    step "creating the volume $source"
    NEW_VOLUME_ID="$(fly volumes create "$source" --app "$APP" --region "$region" "${guest[@]}" \
      --size "${BASH_REMATCH[1]}" --yes --json | read_volume_id)" \
      || die "could not create a volume for $APP. If this goes on, $FALLBACK_HINT"
  fi
  step "creating the next machine"
  # Fly deploys only to a Machine that runs, so this one waits for the release.
  fly machine run "$CURL_IMAGE" --app "$APP" --region "$region" --volume "$NEW_VOLUME_ID:$destination" \
    --metadata "fly_process_group=$group" --metadata fly_platform_version=v2 \
    --metadata "marcel_previous_volume=${OLD_VOLUME_ID:-none}" --restart no "${guest[@]}" -- sleep infinity \
    || die "could not create a machine for $APP. If this goes on, $FALLBACK_HINT"
  NEW_MACHINE_ID="$(find_new_machine_id)" || die "could not find the new machine of $APP"
}

# Fly refuses to delete a volume while a copy still reads it.
delete_volume() {
  local attempt error
  for attempt in 1 2 3 4 5 6; do
    ! error="$(fly volumes destroy "$1" --app "$APP" --yes 2>&1)" || return 0
    sleep 5
  done
  echo "$error" >&2
  return 1
}

# Prints healthy, unhealthy, or unknown when Fly does not answer.
machine_health() {
  local machines machine checks
  machines="$(list_machines)" || { echo unknown; return; }
  machine="$(grep "^{\"id\":\"$1\"" <<<"$machines")" || true
  # Only a check has these two keys together; JSON escapes quotes in its text.
  checks="$(grep -oE '"name":"[^"]*","status":"[^"]*"' <<<"$machine")" || true
  if [ "$(json_value state "$machine")" = started ] && ! grep -qv '"status":"passing"$' <<<"$checks"; then
    echo healthy
  else
    echo unhealthy
  fi
}

wait_until_healthy() {
  local attempt
  for attempt in 1 2 3 4 5 6 7 8 9 10 11 12; do
    [ "$(machine_health "$1")" != healthy ] || return 0
    sleep 5
  done
  return 1
}

remove_previous_machine() {
  local machine_id="$1" volume_id="$2"
  step "removing the previous machine"
  # Fly's proxy learns of each change a moment late.
  sleep 10
  fly machine cordon "$machine_id" --app "$APP" || true
  sleep 10
  fly machine stop "$machine_id" --app "$APP" --wait-timeout 60s || true
  fly machine destroy "$machine_id" --app "$APP" --force || return 1
  [ -z "$volume_id" ] || delete_volume "$volume_id" \
    || step "the previous volume, $volume_id, is left; the next deploy tries again to delete it"
}

finish_interrupted_deploy() {
  local previous_machine next_machine next_machine_id volume_id
  [ "$(wc -l <<<"$APP_MACHINES")" -eq 2 ] || return 1
  while IFS= read -r previous_machine; do
    volume_id="$(json_value volume "$previous_machine")"
    next_machine="$(grep -F "\"marcel_previous_volume\":\"${volume_id:-none}\"" <<<"$APP_MACHINES")" || continue
    next_machine_id="$(json_value id "$next_machine")"
    step "finishing an earlier deploy, which was interrupted"
    # Fly suspends an idle Machine, and its checks then say nothing.
    [ "$(json_value state "$next_machine")" = started ] || fly machine start "$next_machine_id" --app "$APP" || true
    wait_until_healthy "$next_machine_id" || return 1
    remove_previous_machine "$(json_value id "$previous_machine")" "$volume_id" || return 1
    APP_MACHINES="$next_machine"
    return 0
  done <<<"$APP_MACHINES"
  return 1
}

# Fly can create a volume and fail before it prints the id.
name_unknown_volumes() {
  local volumes id
  [ -n "$VOLUMES_BEFORE_DEPLOY" ] || return 0
  volumes="$(list_volumes)" \
    || echo "marcel deploy: see if a new volume is left: fly volumes list --app $APP" >&2
  for id in $(unattached_volume_ids "$volumes"); do
    grep -qF "\"$id\"" <<<"$VOLUMES_BEFORE_DEPLOY" \
      || echo "marcel deploy: this deploy may have left a volume. If so, destroy it yourself: fly volumes destroy $id --app $APP" >&2
  done
}

clean_up() {
  if [ -n "$STAGED_TOKEN" ]; then
    fly secrets unset MARCEL_BOOTSTRAP_TOKEN --app "$APP" --stage >/dev/null \
      || echo "marcel deploy: remove it yourself: fly secrets unset MARCEL_BOOTSTRAP_TOKEN --app $APP" >&2
  fi
  [ -z "$HAS_SWITCHED" ] || return 0
  if [ -z "$NEW_VOLUME_ID" ]; then
    name_unknown_volumes
    return 0
  fi
  # The new machine can have the app before HAS_SWITCHED is set.
  if [ -n "$NEW_MACHINE_ID" ] && [ "$(machine_health "$NEW_MACHINE_ID")" != unhealthy ]; then
    step "keeping both machines, since the new one may have the app; deploy again to finish this deploy"
    return 0
  fi
  step "deleting the new machine and its volume"
  # Fly can create a Machine and then fail, so its id may be unknown.
  [ -n "$NEW_MACHINE_ID" ] || NEW_MACHINE_ID="$(find_new_machine_id)" || true
  [ -z "$NEW_MACHINE_ID" ] || fly machine destroy "$NEW_MACHINE_ID" --app "$APP" --force >/dev/null \
    || echo "marcel deploy: destroy it yourself: fly machine destroy $NEW_MACHINE_ID --app $APP --force" >&2
  delete_volume "$NEW_VOLUME_ID" \
    || echo "marcel deploy: destroy it yourself: fly volumes destroy $NEW_VOLUME_ID --app $APP" >&2
}

explain_several_machines() {
  local machine id volume_id previous_volume_id
  echo "$APP has several machines, and only an app with one can get its next machine first.
If you want several, $USE_ROLLING, which stops the app during each deploy.
If an interrupted deploy left them, keep the newest one that passes its checks, as this shows: fly status --app $APP
Destroy the others with these commands, and then deploy again:"
  while IFS= read -r machine; do
    id="$(json_value id "$machine")"
    volume_id="$(json_value volume "$machine")"
    previous_volume_id="$(json_value marcel_previous_volume "$machine" | grep -vx none)" || true
    echo "$id, created $(json_value created_at "$machine")${previous_volume_id:+, with a copy of $previous_volume_id}:
  fly machine destroy $id --app $APP --force${volume_id:+
  fly volumes destroy $volume_id --app $APP}"
  done <<<"$APP_MACHINES"
}

USE_ROLLING="set strategy = \"rolling\" under [deploy] in $CONFIG"
FALLBACK_HINT="$USE_ROLLING for one deploy, which stops the app"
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
  fly secrets set --stage --app $APP MARCEL_AUTH_SECRET=\"\$(openssl rand -base64 32)\""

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

NEW_MACHINE_ID=""
NEW_VOLUME_ID=""
OLD_MACHINE_ID=""
OLD_VOLUME_ID=""
VOLUMES_BEFORE_DEPLOY=""
HAS_SWITCHED=""
STAGED_TOKEN=""
trap clean_up EXIT
if [ -n "$ADMIN" ]; then
  BOOTSTRAP_TOKEN="$(od -An -N32 -tx1 /dev/urandom | tr -d ' \n')"
  echo "MARCEL_BOOTSTRAP_TOKEN=$BOOTSTRAP_TOKEN" | fly secrets import --app "$APP" --stage
  STAGED_TOKEN=1
fi

BLUE_GREEN=""
WAIT_TIMEOUT=""
MACHINES="$(list_machines)" || die "could not list the machines of $APP"
# Fly's own helpers, such as fly console, are in groups named fly_app_*.
APP_MACHINES="$(sed -n -e '/"fly_process_group":"fly_app_/d' -e '/"fly_process_group":"/p' <<<"$MACHINES")"
if [ -n "$APP_MACHINES" ]; then
  FLY_CONFIG="$(fly config show --local --config "$CONFIG" | tr -d '[:space:]')" \
    || die "fly could not read $CONFIG"
  if ! fly_config_has '"deploy":\{[^{}]*"strategy":"'; then
    # An unfinished machine would count as a reason to stop the app.
    if has_mount && [ "$(running_groups | wc -l)" -eq 1 ] && [ "$(wc -l <<<"$APP_MACHINES")" -gt 1 ] \
      && grep -qF '"marcel_previous_volume":' <<<"$APP_MACHINES"; then
      finish_interrupted_deploy || die "$(explain_several_machines)"
    fi
    WHY_APP_STOPS="$(why_app_stops)"
    if [ -n "$WHY_APP_STOPS" ]; then
      step "this deploy stops the app while its machine is replaced: $WHY_APP_STOPS"
    else
      ! has_mount || [ "$(wc -l <<<"$APP_MACHINES")" -eq 1 ] || die "$(explain_several_machines)"
      step "the running app answers until the new one is ready"
      if has_mount; then
        OLD_MACHINE_ID="$(json_value id "$APP_MACHINES")"
        ! grep -qF '"mounts":[{' <<<"$APP_MACHINES" || OLD_VOLUME_ID="$(required_value volume "$APP_MACHINES")"
        # Fly's rolling deploy cannot create the first volume either.
        [ -n "$OLD_VOLUME_ID" ] || FALLBACK_HINT="remove [[mounts]] from $CONFIG"
        VOLUMES_BEFORE_DEPLOY="$(list_volumes)" || die "could not list the volumes of $APP"
        delete_left_volume
        create_next_machine
      else
        BLUE_GREEN=1
      fi
      # A new Machine can need minutes to prepare a large database.
      fly_config_has '"wait_timeout":"' || WAIT_TIMEOUT=15m
      # Only a health check has these keys, and an interval can be missing.
      ! grep -oE '\{[^{}]*' <<<"$FLY_CONFIG" | grep -E '"(interval|timeout|grace_period|method)":' \
        | grep -qvE '"interval":"([0-9]+ms|1(\.[0-9]+)?s|2s)"' \
        || step "writes wait for every health check, and can fail; set each interval to \"2s\" in $CONFIG"
    fi
  fi
fi

step "sending the app to Fly"
if ! fly deploy "$WORKSPACE/dist" --app "$APP" --config "$CONFIG" --ha=false \
  ${BLUE_GREEN:+--strategy bluegreen} \
  ${NEW_MACHINE_ID:+--strategy rolling --only-machines "$NEW_MACHINE_ID" --dns-checks=false} \
  ${WAIT_TIMEOUT:+--wait-timeout "$WAIT_TIMEOUT"} ${LOCAL_ONLY:+--local-only}; then
  FAILURE_HINTS="; if Fly's builder is the cause, use your own Docker: marcel deploy --local-only${ADMIN:+ --admin $ADMIN}"
  [ -z "$LOCAL_ONLY" ] || FAILURE_HINTS=""
  [ -z "$BLUE_GREEN$NEW_MACHINE_ID" ] || FAILURE_HINTS="$FAILURE_HINTS
If the new machine was not healthy, the previous one keeps the app or takes it back. See: fly logs --app $APP${BLUE_GREEN:+
If Fly found several images, an interrupted deploy left a machine. Find it: fly machine list --app $APP}
If nothing else helps, $FALLBACK_HINT"
  die "fly deploy failed$FAILURE_HINTS"
fi

LEFT_TO_DO=""
if [ -n "$NEW_MACHINE_ID" ]; then
  # fly deploy can succeed without starting a Machine that had stopped.
  wait_until_healthy "$NEW_MACHINE_ID" || die "fly deploy succeeded, but the new machine was not seen to run and pass its checks.
If it does not, the previous one keeps the app or takes it back. See: fly logs --app $APP
Then deploy again. If this goes on, $FALLBACK_HINT"
  HAS_SWITCHED=1
  remove_previous_machine "$OLD_MACHINE_ID" "$OLD_VOLUME_ID" || LEFT_TO_DO="
The previous machine is left. Destroy it: fly machine destroy $OLD_MACHINE_ID --app $APP --force"
fi

step "waiting for $URL"
curl -fsS --retry 60 --retry-delay 2 --retry-all-errors --max-time 60 -o /dev/null "$URL" \
  2>/dev/null || die "$URL does not answer; see: fly logs --app $APP$LEFT_TO_DO"

update_waker || LEFT_TO_DO+="
Its crons may not wake it. Run the same deploy again."

STATUS="$(curl -fsS --max-time 60 "${URL%/}/__marcel/auth/bootstrap-status")" \
  || die "$URL answers, but could not say whether it has an administrator$LEFT_TO_DO"
status_is_true() { grep -q "\"$1\" *: *true" <<<"$STATUS"; }

unknown_administrator() {
  die "the app is running, but it is unknown whether $ADMIN is its administrator.
Run this again: marcel deploy --admin $ADMIN$LEFT_TO_DO"
}
# The HTTP status follows the body, after a space; 000 means no answer.
send_administrator() {
  ANSWER="$(printf '{"token":"%s","email":"%s"}' "$BOOTSTRAP_TOKEN" "$ADMIN" \
    | curl -sS --max-time 60 -w ' %{http_code}' -H 'Content-Type: application/json' \
      --data-binary @- "${URL%/}/__marcel/auth/$1")" || true
  case "${ANSWER##* }" in
    2??) ;;
    4??) die "the app is running, but refused the administrator: ${ANSWER% *}$LEFT_TO_DO" ;;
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
[ -z "$LEFT_TO_DO" ] || die "the app is running, but the deploy is not complete.$LEFT_TO_DO"
echo "Running at $URL"
