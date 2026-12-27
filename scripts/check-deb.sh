#!/usr/bin/env bash
# Installs a Serenity .deb and checks what was installed: scripts/check-deb.sh dist/Serenity-linux-x64.deb
#
# In a bare Debian container, where no window or clipboard library is installed, `dpkg -i` must succeed and the terminal
# interface must run. On this machine, which must have a display and is meant to be a CI runner, the window must open and
# the installed copy must still use the start-up cache it was trained with.
set -euo pipefail

package="$(realpath "${1:?usage: $0 path/to/package.deb}")"
scripts="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

docker run --rm -v "$package:/serenity.deb:ro" -v "$scripts:/scripts:ro" debian:12 \
  bash -c 'dpkg -i /serenity.deb && /scripts/smoke-test-tui.sh /usr/bin/serenity 60'

sudo apt-get install -y "$package"
"$scripts/smoke-test-app-image.sh" /usr/bin/serenity 120
# As root because it moves the cache aside for a moment to see that Serenity starts without it.
sudo --preserve-env=DISPLAY,XAUTHORITY "$scripts/check-aot-cache.sh" /opt/serenity 120
