#!/usr/bin/env bash
# Builds libaccesskit.so from the upstream tag pinned in ci/accesskit/pins.env (#2385), for the architecture it runs on.
#
# usage: ci/accesskit/build-accesskit.sh WORK_DIR OUT_DIR
#   OUT_DIR receives libaccesskit.so (stripped), include/accesskit.h, and licenses/: AccessKit's own terms, those of the
#   crates linked into the library, and those of Rust's standard library, which is linked in too.
#
# Rust and the crates are fetched into WORK_DIR; nothing is installed. Needs git, curl, gcc, binutils and python3.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=ci/accesskit/pins.env
source "$here/pins.env"
work="$(mkdir -p "$1" && cd "$1" && pwd)"
out="$(mkdir -p "$2" && cd "$2" && pwd)"

case "$(uname -m)" in
  x86_64) rustup_sha256="$RUSTUP_SHA256_X86_64" ;;
  aarch64) rustup_sha256="$RUSTUP_SHA256_AARCH64" ;;
  *) echo "no Rust pinned for $(uname -m)" >&2; exit 1 ;;
esac
target="$(uname -m)-unknown-linux-gnu"

source_dir="$work/accesskit-c"
if [ ! -d "$source_dir/.git" ]; then
  git clone --quiet --depth 1 --branch "$ACCESSKIT_TAG" https://github.com/AccessKit/accesskit-c "$source_dir"
fi
actual="$(git -C "$source_dir" rev-parse HEAD)"
if [ "$actual" != "$ACCESSKIT_COMMIT" ]; then
  echo "accesskit-c checkout is $actual, expected $ACCESSKIT_COMMIT ($ACCESSKIT_TAG)" >&2
  exit 1
fi

export RUSTUP_HOME="$work/rustup" CARGO_HOME="$work/cargo" CARGO_TARGET_DIR="$work/target"
export PATH="$CARGO_HOME/bin:$PATH"
curl --fail --silent --show-error --location --retry 5 --output "$work/rustup-init" \
  "https://static.rust-lang.org/rustup/archive/$RUSTUP_VERSION/$target/rustup-init"
echo "$rustup_sha256  $work/rustup-init" | sha256sum --check --quiet
chmod +x "$work/rustup-init"
"$work/rustup-init" -y --no-modify-path --profile minimal --default-toolchain "$RUST_VERSION"

cd "$source_dir"
cargo rustc --locked --release --lib --crate-type cdylib --target "$target"
cp "$CARGO_TARGET_DIR/$target/release/libaccesskit.so" "$out/libaccesskit.so"
strip --strip-unneeded "$out/libaccesskit.so"
mkdir -p "$out/include" "$out/licenses"
cp include/accesskit.h "$out/include/accesskit.h"

cp LICENSE-APACHE LICENSE-MIT LICENSE.chromium AUTHORS "$out/licenses/"
cp "$(rustc --print sysroot)/share/doc/rust/COPYRIGHT-library.html" "$out/licenses/RUST-STANDARD-LIBRARY.html"
cargo metadata --locked --format-version 1 --filter-platform "$target" > "$work/metadata.json"
python3 "$here/../../scripts/accesskit_notices.py" --apache LICENSE-APACHE \
  < "$work/metadata.json" > "$out/licenses/THIRD-PARTY-CRATES.txt"
echo "built $out/libaccesskit.so from $ACCESSKIT_TAG ($ACCESSKIT_COMMIT) with Rust $RUST_VERSION"
