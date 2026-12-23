#!/usr/bin/env bash
# Runs a command, and runs it again (up to three attempts) only when it failed and its output says a download failed:
# scalafmt's fetch of its own core on a runner that could not reach the repository (#2464), or coursier's resolution
# refused by Maven Central with HTTP 429 (#2970). Any other failure fails at once, so a real style, compile or test error
# is never retried. The pause doubles each time, so the next attempt does not land in the same rate-limit window.
# usage: ci/sbt/retry-on-fetch-failure.sh COMMAND [ARG...]
# FETCH_RETRY_SLEEP (the first pause, in seconds) exists for the script's own tests.
set -uo pipefail

attempts=3
pause="${FETCH_RETRY_SLEEP:-30}"
output="$(mktemp)"
trap 'rm -f "$output"' EXIT

for attempt in $(seq 1 "$attempts"); do
  "$@" 2>&1 | tee "$output"
  status="${PIPESTATUS[0]}"
  if ((status == 0)); then
    exit 0
  fi
  if ! grep -q -e "failed to download" -e "Server returned HTTP response code: 429 for URL: " "$output"; then
    exit "$status"
  fi
  echo "::warning::A download failed (attempt $attempt of $attempts): $*" >&2
  if ((attempt < attempts)); then
    sleep "$pause"
    pause=$((pause * 2))
  fi
done

exit "$status"
