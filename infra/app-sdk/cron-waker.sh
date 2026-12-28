#!/bin/sh
# Wakes a sleeping app for its next job. Runs on the cron-waker Machine.
set -eu
# Over an hour, because Fly starts this Machine only about once an hour.
LONGEST_WAIT=4500

while :; do
  # The app keeps this request open while a job runs, so Fly keeps it awake.
  answer="$(curl -fsS --retry 5 --retry-all-errors --max-time 90 "$1")"
  seconds="$(echo "$answer" | sed -n 's/.*"secondsUntilNextJob":\([0-9][0-9]*\).*/\1/p')"
  echo "seconds until the next job: ${seconds:-none}"
  if [ -z "$seconds" ] || [ "$seconds" -gt "$LONGEST_WAIT" ]; then exit 0; fi
  # Early, because the app takes seconds to wake.
  if [ "$seconds" -gt 30 ]; then sleep "$((seconds - 15))"; fi
done
