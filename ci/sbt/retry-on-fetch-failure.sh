#!/usr/bin/env bash
# Runs a command, and runs it again (up to four attempts) only when it failed and its output says a download failed:
# scalafmt's fetch of its own core on a runner that could not reach the repository (#2464), or coursier's resolution
# or sbt's launcher refused by Maven Central with HTTP 429 (#2970, #2974). Any other failure fails at once, so
# a real style, compile or test error is never retried. The pause doubles each time (60, 120, 240 s). Maven Central
# does not say how long it refuses a runner, so those intervals are a guess; 30 and 60 s were too short (run 51219266881, perf shard 3/3).
# usage: ci/sbt/retry-on-fetch-failure.sh COMMAND [ARG...]
# FETCH_RETRY_SLEEP (the first pause, in seconds) exists for the script's own tests.
set -uo pipefail

attempts=4
pause="${FETCH_RETRY_SLEEP:-60}"
output="$(mktemp)"
trap 'rm -f "$output"' EXIT

for attempt in $(seq 1 "$attempts"); do
  "$@" 2>&1 | tee "$output"
  status="${PIPESTATUS[0]}"
  if ((status == 0)); then
    exit 0
  fi
  if ! grep -q -e "failed to download" -e "Server returned HTTP response code: 429 for URL: " \
    -e "retryable HTTP error: .* (HTTP 429)" "$output"; then
    exit "$status"
  fi
  echo "::warning::A download failed (attempt $attempt of $attempts): $*" >&2
  if ((attempt < attempts)); then
    sleep "$pause"
    pause=$((pause * 2))
  fi
done

exit "$status"
