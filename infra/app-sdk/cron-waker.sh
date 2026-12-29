#!/bin/sh
# Runs in the BusyBox sh of the curl image.
set -eu
# Over an hour, because Fly starts this Machine only about once an hour.
LONGEST_WAIT=4500
# The app takes seconds to wake.
LEAD=15

while :; do
  # The app keeps this request open while a job runs, so Fly keeps it awake.
  answer="$(curl -fsS --retry 5 --retry-all-errors --max-time 90 "$1")"
  seconds="$(echo "$answer" | sed -nE 's/.*"secondsUntilNextJob":([0-9]+|null)[,}].*/\1/p')"
  [ -n "$seconds" ] || { echo "unexpected answer: $answer" >&2; exit 1; }
  echo "seconds until the next job: $seconds"
  if [ "$seconds" = null ] || [ "$seconds" -gt "$LONGEST_WAIT" ]; then exit 0; fi
  if [ "$seconds" -gt "$LEAD" ]; then sleep "$((seconds - LEAD))"; fi
done
