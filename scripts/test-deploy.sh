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
cp "$repository_root/infra/app-sdk/deploy.sh" "$repository_root/infra/app-sdk/deploy-to-cloud.sh" \
  "$repository_root/infra/app-sdk/cron-waker.sh" "$sdk/infra/app-sdk/"
cp "$repository_root/infra/app-image/fly.toml" "$sdk/infra/app-image/"
cat > "$sdk/infra/app-sdk/build-image.sh" <<'EOS'
echo build >> "$CALLS"
mkdir -p "$2/dist"
printf '{"crons":[%s]}' "${CRONS:-}" > "$2/dist/schema.json"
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
  "config show") [ -z "${CONFIG_FAILS:-}" ] || refuse "toml: line 3"; cat "$FLY/config" ;;
  "deploy "*)
    [ "${DEPLOY_FAILS:-after}" = after ] || refuse "ensure depot builder failed"
    sed -i.bak 's/ placeholder / next /' "$FLY/machines"
    grep -qE " (web|next)( |$)" "$FLY/machines" || echo "a1 web" >> "$FLY/machines"
    [ -z "${DEPLOY_FAILS:-}" ] || refuse "timed out waiting for health checks" ;;
  "machine list")
    [ -z "${LIST_FAILS:-}" ] || ! grep -q "^fly deploy" "$CALLS" || refuse "no access token available"
    separator=""
    listings="$(grep -c "^fly machine list" "$CALLS")"
    {
    echo "["
    while read -r id name previous_volume; do
      volume="$(sed -n "s/^\([^ ]*\) [^ ]* $id\$/\1/p" "$FLY/volumes")"
      case "$name" in
        web | placeholder | next) group='"fly_process_group": "web"' ;;
        worker) group='"fly_process_group": "worker"' ;;
        console) group='"fly_process_group": "fly_app_console"' ;;
        *) group="" ;;
      esac
      state=started
      check=passing
      if [ "$name" = next ]; then
        [ -e "$FLY/started" ] || state="${NEXT_STATE:-started}"
        [ "$listings" -gt "${NEXT_PASSES_AFTER:-0}" ] || check=critical
        check="${NEXT_CHECK:-$check}"
      fi
      [ "$name" != placeholder ] || check=none
      cat <<JSON
$separator    {
        "id": "$id",
        "name": "$name",
        "state": "$state",
        "region": "fra",
        "created_at": "2026-12-30T01:00:45Z",
        "config": {
            "env": {
                ${MACHINE_ENV-"\"MARCEL_S3_FILE_STORAGE_BUCKET\": \"shop-data\""}
            },
            "guest": {
                "cpu_kind": "performance",
                "cpus": 2,
                "memory_mb": 4096
            },
            "metadata": {
                $group${previous_volume:+, \"marcel_previous_volume\": \"$previous_volume\"}
            },
            "mounts": [
                ${volume:+{ \"path\": \"/data\", \"volume\": \"$volume\", \"name\": \"data\" \}}
            ]
        },
        "events": [
            {
                "id": "01MB27KHVSY1KQ40D8YGHPN5NX",
                "type": "start",
                "status": "started"
            }
        ],
        "checks": [
JSON
      [ "$check" = none ] || cat <<JSON
            {
                "name": "servicecheck-00-http-8080",
                "status": "$check",
                "output": "{\"name\":\"a\",\"status\":\"passing\"},{\"name\":\"b\",\"status\":\"critical\"}"
            }
JSON
      printf '        ]\n    }\n'
      separator=","
    done < "$FLY/machines"
    echo "]"
    } | sed "s/\"${LIST_LACKS:-nothing}\":/\"renamed\":/" ;;
  "volumes list")
    awk 'BEGIN { print "[" } { printf "%s  {\n    \"id\": \"%s\",\n    \"name\": \"%s\",\n    \"attached_machine_id\": %s\n  }", (NR > 1 ? ",\n" : ""), $1, $2, ($3 ? "\"" $3 "\"" : "null") } END { print "\n]" }' "$FLY/volumes" ;;
  "volumes fork" | "volumes create")
    [ "${COPY_FAILS:-}" != before ] || refuse "volume is on an unreachable host"
    echo "vol_new data " >> "$FLY/volumes"
    [ "${COPY_FAILS:-}" != after ] || refuse "connection reset"
    printf '{\n    "id": "vol_new",\n    "name": "data"\n}\n' ;;
  "volumes destroy")
    [[ " ${VOLUMES_IN_USE:-} " != *" $3 "* ]] || refuse "volume is being used for fork"
    ! grep -qE "^$3 [^ ]+ [^ ]" "$FLY/volumes" || refuse "volume is attached to a machine"
    grep -v "^$3 " "$FLY/volumes" > "$FLY/kept" || true
    mv "$FLY/kept" "$FLY/volumes" ;;
  "machine run")
    if [[ "$*" = *" --volume "* ]]; then
      [ "${MACHINE_FAILS:-}" != before ] || refuse "no capacity"
      echo "a2 placeholder $(sed -n 's/.* marcel_previous_volume=\([^ ]*\) .*/\1/p' <<<"$*")" >> "$FLY/machines"
      sed -i.bak 's/^vol_new data $/vol_new data a2/' "$FLY/volumes"
      [ "${MACHINE_FAILS:-}" != after ] || refuse "timed out waiting for the machine to start"
      exit
    fi
    [ -z "${WAKER_FAILS:-}" ] || refuse "no capacity"
    name="$(sed -n 's/^.* --name \([^ ]*\) .*$/\1/p' <<<"$*")"
    ! grep -q " $name$" "$FLY/machines" || refuse "already_exists: unique machine name violation"
    echo "b$(wc -l < "$CALLS" | tr -d ' ')$RANDOM $name" >> "$FLY/machines" ;;
  "machine start") [ -z "${START_FAILS:-}" ] || refuse "no capacity"; touch "$FLY/started" ;;
  "machine stop") [ -z "${STOP_FAILS:-}" ] || refuse "timed out" ;;
  "machine destroy")
    [ "${DESTROY_FAILS:-}" != "$3" ] || refuse "machine is on an unreachable host"
    grep -v "^$3 " "$FLY/machines" > "$FLY/kept" || true
    mv "$FLY/kept" "$FLY/machines"
    sed -i.bak "s/ $3\$/ /" "$FLY/volumes" ;;
  "secrets list")
    ! grep -q " placeholder " "$FLY/machines" || AUTH_SECRET_STATUS=Partial
    sed -e 's/.*/{"name": "&", "digest": "d1", "status": "Deployed"}/' \
      -e "/MARCEL_AUTH_SECRET/s/Deployed/${AUTH_SECRET_STATUS:-Deployed}/" \
      -e 's/, "status": "Unreported"//' "$FLY/secrets" ;;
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
  */admin/handoff)
    printf '%s' "${HANDOFF_ANSWER:-404}"
    [ "${HANDOFF_ANSWER:-}" != 000 ] || exit 28 ;;
  */bootstrap-status)
    echo "{\"needsFirstAdmin\":${NEEDS_ADMIN:-false},\"emailEnabled\":${EMAIL_ENABLED:-true}}" ;;
  */bootstrap | */administrator-link)
    cat > "$BOOTSTRAP_BODY"
    printf '%s' "${BOOTSTRAP_ANSWER:-$LINK_ANSWER}"
    [ "${BOOTSTRAP_ANSWER:-}" != " 000" ] || exit 28 ;;
esac
EOS
chmod +x "$fixture_root"/bin/*
export PATH="$fixture_root/bin:$PATH" CALLS="$fixture_root/calls"
export FLY="$fixture_root/fly account" AWS_PROFILE=other AWS_SESSION_TOKEN=other
export ADMIN_LINK="https://shop.fly.dev/auth/reset-password#token=abc-_.def"
export LINK_ANSWER="{\"administrator\":\"awaiting_password\",\"link\":\"$ADMIN_LINK\"} 200"
export BOOTSTRAP_BODY="$fixture_root/bootstrap"
app="$fixture_root/my app"

new_app() {
  rm -rf "$app" "$FLY"
  mkdir "$app" "$FLY"
  touch "$app/project.scala" "$FLY/machines" "$FLY/volumes" "$FLY/secrets" "$FLY/imported" "$FLY/terms"
  cat > "$FLY/config" <<'EOS'
{
  "app": "shop",
  "deploy": null,
  "env": {
    "MARCEL_APP_ID": "shop"
  },
  "mounts": null,
  "http_service": {
    "internal_port": 8080,
    "checks": [
      {
        "interval": "2s",
        "timeout": "5s"
      }
    ]
  }
}
EOS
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

rolling="^fly deploy .*/dist --app shop --config .*/fly.toml --ha=false$"
expect_silent_rolling() {
  expect_call "$1" "$rolling"
  expect_no_call "$1" "/admin/handoff$"
  ! grep -qF "stops the app" "$fixture_root/output" || fail "$1: said that it stops the app"
}
LOCATION_FAILURES=2 deploy --name shop --region gru --org acme || fail "a first deploy"
expect_no_call "a first deploy" "fly storage create .*--yes"
expect_call "a first deploy" "^fly apps create shop --org acme$"
expect_call "a first deploy" "^npx .* set-locations shop-data-[0-9a-f]{8} --locations gru as tid_x tsec_x$"
expect_silent_rolling "a first deploy"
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

expect_rolling() {
  HANDOFF_ANSWER="${HANDOFF_ANSWER:-401}" deploy || fail "$1"
  expect_call "$1" "$rolling"
  expect_output "$1" "this deploy stops the app while its machine is replaced: $2"
}
expect_blue_green() {
  HANDOFF_ANSWER=401 deploy || fail "$1"
  expect_call "$1" "${rolling%$} --strategy bluegreen$2$"
  expect_output "$1" "the running app answers until the new one is ready"
}
with_config() { sed "$1" "$fixture_root/config" > "$FLY/config"; }
cp "$FLY/config" "$fixture_root/config"

HANDOFF_ANSWER=404 expect_rolling "an older framework" "the running release cannot hand it over"
HANDOFF_ANSWER=502 expect_rolling "a broken app" "it did not say whether it can go on meanwhile (HTTP 502)"
HANDOFF_ANSWER=000 expect_rolling "no answer" "it did not say whether it can go on meanwhile (HTTP 000)"
echo ANOTHER_SECRET >> "$FLY/secrets"
for status in Staged Partial Unknown; do
  AUTH_SECRET_STATUS="$status" expect_rolling "auth secret: $status" "the running machine may have another MARCEL_AUTH_SECRET"
done
AUTH_SECRET_STATUS=Unreported expect_rolling "an older fly" "fly did not say whether MARCEL_AUTH_SECRET changed"
with_config 's/"checks"/"machine_checks"/'
expect_rolling "no health check" "$app/fly.toml has no health check"
for host in 0.0.0.0 localhost ::1; do
  with_config "s/\"env\": {/&\"MARCEL_HOST\": \"$host\",/"
  expect_rolling "the host $host" "MARCEL_HOST in $app/fly.toml keeps the new machine from reaching the running one"
done
with_config 's/"deploy": null/"deploy": { "strategy": "canary" }/'
HANDOFF_ANSWER=401 deploy || fail "a strategy of the owner"
expect_silent_rolling "a strategy of the owner"

with_config ""
expect_blue_green "a handoff" " --wait-timeout 10m"
expect_call "a handoff" "^fly config show --local --config .*/fly.toml$"
slow_check="writes wait for every health check, and can fail"
! grep -qF "$slow_check" "$fixture_root/output" || fail "a handoff: warned of a slow check"
for check in '"interval": "15s"' '"interval": "1m0s", "headers": { "a": "b" }' '"timeout": "5s"'; do
  with_config "s/\"checks\": \[/& { $check },/"
  expect_blue_green "a slow check beside a fast one" " --wait-timeout 10m"
  expect_output "a slow check beside a fast one" "$slow_check"
done
for check in 's/"checks": \[/"tcp_checks": [/' 's/"mounts": null/"checks": { "alive": { "interval": "2s" } }/; s/"checks": \[/"none": [/'; do
  with_config "$check"
  expect_blue_green "another kind of check" " --wait-timeout 10m"
done
for variable in '"MARCEL_HOST": "::"' '"MARCEL_HOST": "fly-local-6pn"' '"strategy": "canary"'; do
  with_config "s/\"env\": {/&$variable,/"
  expect_blue_green "the variable $variable" " --wait-timeout 10m"
done
with_config 's/"deploy": null/"deploy": { "wait_timeout": "20m0s" }/'
expect_blue_green "a wait of the owner" ""
with_config ""

! HANDOFF_ANSWER=401 DEPLOY_FAILS=1 deploy || fail "a failed handoff: succeeded"
expect_output "a failed handoff" "marcel deploy --local-only"
expect_output "a failed handoff" "See: fly logs --app shop"
expect_output "a failed handoff" "Find it: fly machine list --app shop"
expect_output "a failed handoff" "set strategy = \"rolling\" under [deploy] in $app/fly.toml for one deploy"
! CONFIG_FAILS=1 deploy || fail "an unreadable fly.toml: deployed"
expect_output "an unreadable fly.toml" "fly could not read $app/fly.toml"
expect_no_call "an unreadable fly.toml" "^fly deploy"

mounts() { with_config "s|\"deploy\": null|&, \"processes\": { ${2:-\"web\": \"java -jar app.jar\"} }|; s|\"mounts\": null|\"mounts\": [ { \"source\": \"data\", \"destination\": \"/data\"$1 } ]|"; }
with_volume() {
  echo "a1 web $1" > "$FLY/machines"
  printf 'vol_other data \nvol_old data a1\n' > "$FLY/volumes"
  mounts ""
}
volume_deploy() { HANDOFF_ANSWER=401 deploy "$@"; }
expect_volumes() { [ "$(sed 's/ $//' "$FLY/volumes" | paste -sd , -)" = "$2" ] || fail "$1: other volumes: $(cat "$FLY/volumes")"; }
expect_machines() { [ "$(cut -d' ' -f1 "$FLY/machines" | paste -sd , -)" = "$2" ] || fail "$1: other machines"; }
next_only="${rolling%$} --strategy rolling --only-machines a2 --dns-checks=false --wait-timeout 10m$"

with_volume ""
volume_deploy || fail "a volume"
expect_output "a volume" "the running app answers until the new one is ready"
expect_call "a volume" "^fly volumes fork vol_old --app shop --name data "
expect_call "a volume" "^fly machine run .* --region fra --volume vol_new:/data --metadata fly_process_group=web .* --vm-cpu-kind performance --vm-cpus 2 --vm-memory 4096 -- sleep infinity$"
expect_call "a volume" "$next_only"
[ "$(grep -oE '^fly (volumes fork|deploy|machine (run|cordon|stop|destroy)|volumes destroy)' "$CALLS" | cut -c5- | paste -sd , -)" \
  = "volumes fork,machine run,deploy,machine cordon,machine stop,machine destroy,volumes destroy" ] || fail "a volume: another order"
expect_machines "a volume" a2
expect_volumes "a volume" "vol_other data,vol_new data a2"

with_volume ""
NEXT_PASSES_AFTER=5 volume_deploy || fail "a check that passes late"
expect_machines "a check that passes late" a2
for health in "NEXT_STATE=stopped" "NEXT_PASSES_AFTER=99" "NEXT_CHECK=none"; do
  with_volume ""
  ! (export "${health?}"; volume_deploy) || fail "a release that never ran, $health: succeeded"
  expect_output "a release that never ran" "the new machine was not seen to run and pass its checks"
  expect_machines "a release that never ran" a1
  expect_volumes "a release that never ran" "vol_other data,vol_old data a1"
done

interrupted_deploy() {
  rm -f "$FLY/started"
  printf '%s\n' "$@" > "$FLY/machines"
  printf 'vol_other data \nvol_old data a1\nvol_mid data a7\n' > "$FLY/volumes"
  mounts ""
}
for order in "a1 web,a7 next vol_old" "a7 next vol_old,a1 web"; do
  interrupted_deploy "${order%,*}" "${order#*,}"
  volume_deploy || fail "a deploy after an interrupted one"
  expect_output "a deploy after an interrupted one" "finishing an earlier deploy, which was interrupted"
  [ "$(grep -oE '^fly (volumes (fork|destroy)|machine destroy) [^ ]+' "$CALLS" | cut -c5- | paste -sd , -)" \
    = "machine destroy a1,volumes destroy vol_old,volumes fork vol_mid,machine destroy a7,volumes destroy vol_mid" ] \
    || fail "a deploy after an interrupted one: another order"
  expect_machines "a deploy after an interrupted one" a2
  expect_volumes "a deploy after an interrupted one" "vol_other data,vol_new data a2"
done
interrupted_deploy "a1 web" "a7 next none"
printf 'vol_mid data a7\n' > "$FLY/volumes"
volume_deploy || fail "a deploy after an interrupted first volume"
expect_machines "a deploy after an interrupted first volume" a2
expect_volumes "a deploy after an interrupted first volume" "vol_new data a2"
interrupted_deploy "a1 web" "a7 next vol_old"
NEXT_STATE=suspended volume_deploy || fail "a deploy after an interrupted one that sleeps"
expect_call "a deploy after an interrupted one that sleeps" "^fly machine start a7 --app shop$"
expect_volumes "a deploy after an interrupted one that sleeps" "vol_other data,vol_new data a2"
for left in "next START_FAILS=1 NEXT_STATE=stopped" "next NEXT_CHECK=none" "placeholder"; do
  read -r -a health <<<"${left#* }"
  interrupted_deploy "a1 web" "a7 ${left%% *} vol_old"
  ! (export "${health[@]}"; volume_deploy) || fail "an unfinished machine, $left: deployed"
  expect_output "an unfinished machine" "a7, created 2026-12-30T01:00:45Z, with a copy of vol_old:"
  expect_no_call "an unfinished machine" "^fly (deploy|machine (stop|destroy)|volumes)"
done

for failure in LIST_FAILS=1 DEPLOY_FAILS=after; do
  with_volume ""
  ! (export "${failure?}"; volume_deploy) || fail "a new machine that may have the app, $failure: succeeded"
  expect_output "a new machine that may have the app" "deploy again to finish this deploy"
  expect_machines "a new machine that may have the app" a1,a2
  expect_volumes "a new machine that may have the app" "vol_other data,vol_old data a1,vol_new data a2"
done
sed -i.bak 's/a2/a7/; s/vol_new/vol_mid/' "$FLY/machines" "$FLY/volumes"
volume_deploy || fail "a deploy after one that kept both machines"
expect_machines "a deploy after one that kept both machines" a2
expect_volumes "a deploy after one that kept both machines" "vol_other data,vol_new data a2"

with_volume ""
VOLUMES_IN_USE=vol_old volume_deploy || fail "a slow copy"
expect_output "a slow copy" "the next deploy tries again to delete it"
expect_output "a slow copy" "volume is being used for fork"
expect_volumes "a slow copy" "vol_other data,vol_old data,vol_new data a2"
with_volume vol_left
echo "vol_left data " >> "$FLY/volumes"
volume_deploy || fail "a volume left by a slow copy"
expect_volumes "a volume left by a slow copy" "vol_other data,vol_new data a2"
with_volume vol_left
echo "vol_left data " >> "$FLY/volumes"
VOLUMES_IN_USE=vol_left volume_deploy || fail "a volume left twice"
expect_output "a volume left twice" "Destroy it yourself: fly volumes destroy vol_left --app shop"

with_volume ""
printf 'a5 owner\na6 console\n' >> "$FLY/machines"
volume_deploy || fail "machines of the owner beside a volume"
expect_machines "machines of the owner beside a volume" a5,a6,a2

with_volume ""
STOP_FAILS=1 volume_deploy || fail "a previous machine that does not stop"
expect_machines "a previous machine that does not stop" a2
with_volume ""
! CRONS='{"key": "daily"}' NEEDS_ADMIN=true DESTROY_FAILS=a1 volume_deploy --admin ana@example.com \
  || fail "a previous machine that is left: succeeded"
expect_output "a previous machine that is left" "Destroy it: fly machine destroy a1 --app shop --force"
expect_output "a previous machine that is left" "    $ADMIN_LINK"
grep -q " cron-waker-" "$FLY/machines" || fail "a previous machine that is left: no waker"

with_volume ""
sed -i.bak 's/"deploy": null/"deploy": { "strategy": "rolling" }/' "$FLY/config"
volume_deploy || fail "a volume and a strategy of the owner"
expect_silent_rolling "a volume and a strategy of the owner"
expect_no_call "a volume and a strategy of the owner" "^fly (volumes|machine (run|destroy))"

with_volume ""
MACHINE_ENV="" expect_rolling "uploads on the volume" "it keeps uploaded files on its own disk"
expect_output "uploads on the volume" "set MARCEL_S3_FILE_STORAGE_BUCKET in $app/fly.toml"
expect_no_call "uploads on the volume" "^fly volumes"
echo MARCEL_S3_FILE_STORAGE_BUCKET >> "$FLY/secrets"
MACHINE_ENV="" volume_deploy || fail "an upload bucket in a secret"
expect_volumes "an upload bucket in a secret" "vol_other data,vol_new data a2"

with_volume ""
! DEPLOY_FAILS=1 volume_deploy --admin ana@example.com || fail "a failed deploy with a volume: succeeded"
expect_output "a failed deploy with a volume" 'set strategy = "rolling" under [deploy]'
! grep -qF "several images" "$fixture_root/output" || fail "a failed deploy with a volume: a hint for blue-green"
expect_machines "a failed deploy with a volume" a1
expect_volumes "a failed deploy with a volume" "vol_other data,vol_old data a1"
! grep -q MARCEL_BOOTSTRAP_TOKEN "$FLY/secrets" || fail "a failed deploy with a volume: left the token in the app"
! COPY_FAILS=before volume_deploy || fail "a copy that Fly refuses: succeeded"
expect_output "a copy that Fly refuses" "could not copy the volume of shop"
expect_output "a copy that Fly refuses" 'set strategy = "rolling" under [deploy]'
! grep -qF "fly volumes destroy" "$fixture_root/output" || fail "a copy that Fly refuses: named a volume"
! COPY_FAILS=after volume_deploy || fail "a copy without an answer: succeeded"
[ "$(grep -oE 'fly volumes destroy .*' "$fixture_root/output")" = "fly volumes destroy vol_new --app shop" ] \
  || fail "a copy without an answer: did not name the new volume"
expect_no_call "a copy without an answer" "^fly volumes destroy"
with_volume ""
for field in region cpu_kind cpus memory_mb volume; do
  ! LIST_LACKS="$field" volume_deploy || fail "a machine without its $field: deployed"
  expect_output "a machine without its $field" "fly did not say the $field of shop"
  expect_no_call "a machine without its $field" "^fly (deploy|volumes (fork|create)|machine run)"
done
for moment in before after; do
  ! MACHINE_FAILS="$moment" volume_deploy || fail "a machine that fails $moment its creation: succeeded"
  expect_no_call "a machine that fails $moment its creation" "^fly deploy"
  expect_machines "a machine that fails $moment its creation" a1
  expect_volumes "a machine that fails $moment its creation" "vol_other data,vol_old data a1"
done
HANDOFF_ANSWER=404 deploy || fail "a volume and an older framework"
expect_output "a volume and an older framework" "the running release cannot hand it over"
expect_call "a volume and an older framework" "$rolling"
expect_no_call "a volume and an older framework" "^fly volumes"
echo "a3 worker" >> "$FLY/machines"
expect_rolling "several process groups with a volume" "it has a volume and several process groups"
with_volume vol_left
echo "a3 worker" >> "$FLY/machines"
expect_rolling "a second group beside a machine of an earlier deploy" "it has a volume and several process groups"
with_volume ""
for processes in '"web": "java", "worker": "java -Dx={\\"a\\"}"' '"other": ""'; do
  mounts "" "$processes"
  expect_rolling "the process groups $processes" "it has a volume and several process groups"
  expect_no_call "the process groups $processes" "^fly (volumes|machine run)"
done
with_volume ""
echo "a3 web" >> "$FLY/machines"
HANDOFF_ANSWER=404 expect_rolling "two machines and an older framework" "the running release cannot hand it over"
with_volume ""
echo "a3 web" >> "$FLY/machines"
! volume_deploy || fail "two machines with a volume: deployed"
expect_output "two machines with a volume" 'If you want several, set strategy = "rolling" under [deploy]'
! grep -qF "the running app answers" "$fixture_root/output" || fail "two machines with a volume: said that it goes on"
[[ "$(cat "$fixture_root/output")" = *"a1, created 2026-12-30T01:00:45Z:
  fly machine destroy a1 --app shop --force
  fly volumes destroy vol_old --app shop
a3, created 2026-12-30T01:00:45Z:
  fly machine destroy a3 --app shop --force" ]] || fail "two machines with a volume: other commands"
expect_no_call "two machines with a volume" "^fly (deploy|volumes)"

echo "a1 web" > "$FLY/machines"
for size in "" ', "initial_size": "3gb"'; do
  : > "$FLY/volumes"
  echo "a1 web" > "$FLY/machines"
  mounts "$size"
  volume_deploy || fail "a first volume"
  expected_size=1
  [ -z "$size" ] || expected_size=3
  expect_call "a first volume" "^fly volumes create data --app shop --region fra --vm-cpu-kind performance --vm-cpus 2 --vm-memory 4096 --size $expected_size --yes --json$"
  expect_no_call "a first volume" "^fly volumes (fork|destroy)"
  expect_machines "a first volume" a2
done
echo "a1 web" > "$FLY/machines"
! COPY_FAILS=before volume_deploy || fail "a first volume that Fly refuses: succeeded"
expect_output "a first volume that Fly refuses" "remove [[mounts]] from $app/fly.toml"
mounts ', "initial_size": "900mb"'
! volume_deploy || fail "a size in megabytes: deployed"
expect_output "a size in megabytes" "write initial_size in $app/fly.toml in gigabytes"
with_config ""

deploy --local-only || fail "a local build"
expect_call "a local build" "^fly deploy .* --local-only$"
last_line() { tail -n 1 "$fixture_root/output"; }
! DEPLOY_FAILS=1 deploy --admin ana@example.com || fail "a failed Fly build: succeeded"
[[ "$(last_line)" = *": marcel deploy --local-only --admin ana@example.com" ]] || fail "a failed Fly build: last line"
[ "$(grep '^curl ' "$CALLS")" = "curl https://shop.fly.dev/__marcel/admin/handoff" ] \
  || fail "a failed Fly build: called the app"
! DEPLOY_FAILS=1 deploy --local-only || fail "a failed local build: succeeded"
[ "$(last_line)" = "marcel deploy: fly deploy failed" ] || fail "a failed local build: last line"

bootstrap_token() { sed -n 's/^MARCEL_BOOTSTRAP_TOKEN=//p' "$FLY/imported" | tail -n 1; }
expect_link() { grep -qxF "    $ADMIN_LINK" "$fixture_root/output" || fail "$1: no link"; }
expect_no_link() { ! grep -qF "#token=" "$fixture_root/output" || fail "$1: printed a link"; }
expect_token_removed() { ! grep -q MARCEL_BOOTSTRAP_TOKEN "$FLY/secrets" || fail "$1: left the token in the app"; }

NEEDS_ADMIN=true deploy --admin ana@example.com || fail "a first administrator"
expect_link "a first administrator"
expect_output "a first administrator" "get another: marcel deploy --admin ana@example.com"
[ -n "$(bootstrap_token)" ] || fail "a first administrator: no token"
[ "$(cat "$BOOTSTRAP_BODY")" = "{\"token\":\"$(bootstrap_token)\",\"email\":\"ana@example.com\"}" ] \
  || fail "a first administrator: sent another body"
expect_call "a first administrator" "^fly secrets unset MARCEL_BOOTSTRAP_TOKEN --app shop --stage$"
expect_token_removed "a first administrator"
deploy --admin ana@example.com || fail "an administrator without a password"
expect_link "an administrator without a password"

NEEDS_ADMIN=true EMAIL_ENABLED=false deploy --admin ana@example.com || fail "no email sign-in"
expect_output "no email sign-in" "Administrator: ana@example.com"
expect_call "no email sign-in" "/bootstrap$"
expect_no_link "no email sign-in"
[ "$(cat "$BOOTSTRAP_BODY")" = "{\"token\":\"$(bootstrap_token)\",\"email\":\"ana@example.com\"}" ] \
  || fail "no email sign-in: sent another body"

! NEEDS_ADMIN=true BOOTSTRAP_ANSWER='{"error":"NO_LOGIN_METHOD"} 422' deploy --admin ana@example.com \
  || fail "a refused administrator: succeeded"
expect_output "a refused administrator" 'refused the administrator: {"error":"NO_LOGIN_METHOD"}'
expect_token_removed "a refused administrator"

NEEDS_ADMIN=true BOOTSTRAP_ANSWER='{"administrator":"added","link":null} 200' \
  deploy --admin ana@example.com || fail "an administrator who can enter"
expect_output "an administrator who can enter" "Administrator: ana@example.com"
expect_no_link "an administrator who can enter"

for answer in " 000" "Bad Gateway 502" "{} 200" '{"link":null} 200' \
  '{"administrator":"awaiting_password","link":null} 200' \
  "{\"administrator\":\"not_needed\",\"link\":\"$ADMIN_LINK\"} 200"; do
  ! NEEDS_ADMIN=true BOOTSTRAP_ANSWER="$answer" deploy --admin ana@example.com \
    || fail "a lost answer: succeeded"
  expect_output "a lost answer" "it is unknown whether ana@example.com is its administrator"
  expect_token_removed "a lost answer"
done

for email_enabled in true false; do
  BOOTSTRAP_ANSWER='{"administrator":"not_needed","link":null} 200' EMAIL_ENABLED="$email_enabled" deploy --admin ana@example.com \
    || fail "an unneeded administrator"
  expect_output "an unneeded administrator" "this run did not add ana@example.com"
  expect_no_call "an unneeded administrator" "/bootstrap$"
  expect_no_link "an unneeded administrator"
  expect_token_removed "an unneeded administrator"
done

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
expect_output "no auth secret" 'fly secrets set --stage --app shop MARCEL_AUTH_SECRET="$(openssl rand -base64 32)"'
expect_no_call "no auth secret" "^build|fly deploy"

new_app
! DEPLOY_FAILS=1 deploy --name shop || fail "a first deploy that Fly cannot build: succeeded"
echo "a2 cron-waker-0123abcd" > "$FLY/machines"
AUTH_SECRET_STATUS=Staged deploy || fail "a deploy without a running machine"
expect_silent_rolling "a deploy without a running machine"

new_app
deploy --name shop || fail "an app without crons"
expect_no_call "an app without crons" "fly machine (run|destroy)"
export CRONS='{"key": "daily"}'
deploy || fail "an app with crons"
expect_call "an app with crons" "^fly machine run curlimages/curl:[0-9.]+@sha256:[0-9a-f]{64} --app shop --region iad --name cron-waker-[0-9a-f]{8} --schedule hourly --restart no "
expect_call "an app with crons" "^done cron-waker https://shop.fly.dev/__marcel/next-job$"
expect_no_call "an app with crons" "fly machine destroy"

waker_id() { sed -n 's/ cron-waker-.*$//p' "$FLY/machines"; }
old_waker="$(waker_id)"
deploy || fail "a second deploy with crons"
[ "$(grep -oE "machine (run|destroy .*)" "$CALLS" | paste -sd ,)" = "machine run,machine destroy $old_waker --app shop --force" ] \
  || fail "a second deploy with crons: did not replace the waker"
old_waker="$(waker_id)"
! WAKER_FAILS=1 deploy || fail "a waker that Fly refuses: succeeded"
expect_output "a waker that Fly refuses" "Its crons may not wake it"
expect_no_call "a waker that Fly refuses" "fly machine destroy"
! WAKER_FAILS=1 NEEDS_ADMIN=true deploy --admin ana@example.com || fail "an administrator without a waker: succeeded"
expect_link "an administrator without a waker"
expect_output "an administrator without a waker" "Its crons may not wake it"
for answer in " 000" "NO_LOGIN_METHOD 422"; do
  ! NEEDS_ADMIN=true BOOTSTRAP_ANSWER="$answer" deploy --admin ana@example.com \
    || fail "crons and no administrator: succeeded"
  expect_call "crons and no administrator" "^fly machine run "
  expect_call "crons and no administrator" "^fly machine destroy $old_waker "
  old_waker="$(waker_id)"
  ! WAKER_FAILS=1 NEEDS_ADMIN=true BOOTSTRAP_ANSWER="$answer" deploy --admin ana@example.com \
    || fail "no waker and no administrator: succeeded"
  expect_output "no waker and no administrator" "the app is running, but"
  expect_output "no waker and no administrator" "Its crons may not wake it"
done
CRONS="" deploy || fail "crons removed"
expect_no_call "crons removed" "fly machine run"
expect_call "crons removed" "^fly machine destroy $old_waker "
[ "$(cat "$FLY/machines")" = "a1 web" ] || fail "crons removed: other machines are left"

set_wake() { sed -i.bak "s/^.*MARCEL_WAKE_EVERY = .*/  MARCEL_WAKE_EVERY = \"$1\"/" "$app/fly.toml"; }
set_wake daily
deploy || fail "a daily wake"
expect_call "a daily wake" "--schedule daily "
CRONS="" deploy || fail "a daily wake without crons"
expect_no_call "a daily wake without crons" "fly machine run"
set_wake off
deploy || fail "wakes off"
expect_no_call "wakes off" "fly machine run"
set_wake 15m
! deploy || fail "an unknown interval: deployed"
expect_output "an unknown interval" "must be hourly, daily, weekly, monthly or off, not 15m"
expect_no_call "an unknown interval" "^build$|fly deploy"
set_wake hourly
for always_on in '"off"' false; do
  sed -i.bak "s/auto_stop_machines = .*/auto_stop_machines = $always_on/" "$app/fly.toml"
  deploy || fail "auto_stop_machines = $always_on"
  expect_no_call "auto_stop_machines = $always_on" "fly machine run"
done
export CRONS=""

mkdir "$fixture_root/waker"
cat > "$fixture_root/waker/curl" <<'EOS'
#!/usr/bin/env bash
answer="$(sed -n 1p "$ANSWERS")"
sed -i.bak 1d "$ANSWERS"
[ "$answer" != fail ] || exit 22
echo "{\"secondsUntilNextJob\":$answer}"
EOS
printf '#!/usr/bin/env bash\necho "sleep $1" >> "$CALLS"\n' > "$fixture_root/waker/sleep"
chmod +x "$fixture_root"/waker/*
export ANSWERS="$fixture_root/answers"
waker_sleeps() {
  : > "$CALLS"
  printf '%s\n' "$@" > "$ANSWERS"
  PATH="$fixture_root/waker:$PATH" sh "$sdk/infra/app-sdk/cron-waker.sh" URL > "$fixture_root/output" 2>&1 || echo failed
  paste -sd , "$CALLS"
}
[ -z "$(waker_sleeps null)" ] || fail "no job: waited"
[ -z "$(waker_sleeps 86400)" ] || fail "a job tomorrow: waited"
[ "$(waker_sleeps 1200 0 0 86400)" = "sleep 1185" ] || fail "a job in 20 minutes: other sleeps"
[ "$(waker_sleeps 25 null)" = "sleep 10" ] || fail "a job in 25 seconds: other sleeps"
[ "$(waker_sleeps 3600 600 null)" = "sleep 3585,sleep 585" ] || fail "two jobs: other sleeps"
[ "$(waker_sleeps fail)" = failed ] || fail "an app that does not answer: succeeded"
[ "$(waker_sleeps '"soon"')" = failed ] || fail "an unreadable answer: succeeded"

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
