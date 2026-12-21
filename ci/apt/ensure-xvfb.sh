#!/usr/bin/env bash
# Makes `xvfb-run` available to a job that needs a virtual display (#2464). GitHub's Ubuntu images ship xvfb, so this
# normally does nothing: a bare `apt-get update` there failed a job because an unrelated list on the image answered 403.
# A runner without it fetches xvfb through install-packages.sh, which retries.
# usage: ci/apt/ensure-xvfb.sh [ARCHIVE_DIR]
set -uo pipefail

if command -v xvfb-run > /dev/null 2>&1; then
  echo "xvfb-run is already installed: $(command -v xvfb-run)" >&2
  exit 0
fi

exec "$BASH" "$(dirname "$0")/install-packages.sh" "${1:-$HOME/apt-archives}" false xvfb
