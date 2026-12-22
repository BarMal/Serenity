#!/usr/bin/env bash
# Runs a command, and runs it again (up to three attempts) only when it failed and its output says a download failed,
# as scalafmt's fetch of its own core did on a runner that could not reach the repository (#2464). Any other failure
# fails at once, so a real style or compile error is never retried.
# usage: ci/sbt/retry-on-fetch-failure.sh COMMAND [ARG...]
# FETCH_RETRY_SLEEP exists for the script's own tests.
set -uo pipefail

attempts=3
pause="${FETCH_RETRY_SLEEP:-20}"
output="$(mktemp)"
trap 'rm -f "$output"' EXIT

for attempt in $(seq 1 "$attempts"); do
  "$@" 2>&1 | tee "$output"
  status="${PIPESTATUS[0]}"
  if ((status == 0)); then
    exit 0
  fi
  if ! grep -q "failed to download" "$output"; then
    exit "$status"
  fi
  echo "::warning::A download failed (attempt $attempt of $attempts): $*" >&2
  if ((attempt < attempts)); then
    sleep "$pause"
  fi
done

exit "$status"
