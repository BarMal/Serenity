#!/usr/bin/env bash
# Builds the DNG-free Skiko natives for one runner group and leaves them as a Maven repository tree (#2028).
#
#   ci/skiko/build-natives.sh <linux-x64|linux-arm64|macos|windows> <work dir> <output repository dir> <phase>
#
# Phases, each a step of the workflow so its time and timeout are its own:
#   fetch-skiko        clone Skiko at SKIKO_TAG and patch it
#   fetch-skia         clone Skia at SKIA_TAG and patch it (skipped when the cached Skia archives are restored)
#   skia-linux-inside  run inside ubuntu:20.04, as upstream's Skia workflow does: toolchain, build, archive
#   skia               macOS and Windows, on the runner: build and archive
#   skiko              build the Skiko runtime jars (core, ganesh and platform) from the Skia archives (Linux: inside
#                      Skiko's own build image)
#   skiko-api          build the patched Kotlin API jar (skiko-awt); the same for every platform, so one group builds it
#   collect            copy the Maven tree to the output directory
#   all                every phase but skia-linux-inside, in order (the API jar only for linux-x64; Linux needs the container,
#                      so use the workflow)
#
# The Skia archives are what Skiko itself downloads from JetBrains/skia releases; building Skiko from them, and caching
# them, means a failure in the Skiko step costs minutes, not another Skia build. Steps follow JetBrains/skia's
# .github/workflows/build_for_skiko.yml at SKIA_TAG and JetBrains/skiko's publish-dry-run workflow at SKIKO_TAG, with
# ci/skiko/*.patch applied; see pins.env.
set -euo pipefail

# Nothing here may wait for input: an installer that asks a question blocks a CI job until its timeout.
export DEBIAN_FRONTEND=noninteractive

group="${1:?runner group}"
work="${2:?work dir}"
out="${3:?output repository dir}"
phase="${4:?phase}"
here="$(cd "$(dirname "$0")" && pwd)"
# shellcheck source=pins.env
. "$here/pins.env"
# shellcheck source=natives-version.env
. "$here/natives-version.env"

case "$group" in
  linux-x64)   os=linux;   machines=(x64) ;;
  linux-arm64) os=linux;   machines=(arm64) ;;
  macos)       os=macos;   machines=(x64 arm64) ;;
  windows)     os=windows; machines=(x64 arm64) ;;
  *) echo "unknown runner group: $group" >&2; exit 2 ;;
esac
titled_os="$(tr '[:lower:]' '[:upper:]' <<<"${os:0:1}")${os:1}"

skia="$work/skia"
skiko="$work/skiko"
zips="$work/skia-zips"
skia_dir="$work/skia-dir"
mkdir -p "$work" "$zips"

# A container runs as root over a checkout the runner user made; git refuses that unless told it is expected.
trust_checkouts() {
  if [ "$(id -u)" = 0 ] && command -v git >/dev/null; then git config --global --add safe.directory '*'; fi
}

# The flags upstream's Skia workflow passes for this target: Dawn is built everywhere but Linux.
skia_flags() {
  flags=(--gpu-as-extension --enable-graphite)
  if [ "$os" != linux ]; then flags+=(--enable-graphite-dawn); fi
}

# Replaces the one line of `file` that is exactly `old` (ignoring its indentation) with `new` at the same indentation, and
# fails unless there was exactly one such line. Used for the two single-line edits to Skiko, which a patch's context lines
# would tie to one Skiko release (#2879).
edit_line() {
  python3 - "$1" "$2" "$3" <<'PY'
import sys
path, old, new = sys.argv[1:]
lines = open(path, encoding="utf-8").read().split("\n")
hits = [i for i, line in enumerate(lines) if line.strip() == old]
if len(hits) != 1:
    sys.exit(f"{path}: expected exactly one line '{old}', found {len(hits)}")
line = lines[hits[0]]
indent = line[: len(line) - len(line.lstrip())]
lines[hits[0]] = indent + new if new else None
open(path, "w", encoding="utf-8").write("\n".join(l for l in lines if l is not None))
print(f"{path}: '{old}' -> '{new or '(removed)'}'")
PY
}

fetch_skiko() {
  git clone --quiet --depth 1 --branch "$SKIKO_TAG" https://github.com/JetBrains/skiko "$skiko"
  git -C "$skiko" apply --verbose "$here/skiko-read-pixels-into.patch" "$here/skiko-free-shaping-fonts.patch"
  # The DNG SDK: the JVM macOS build links it into the core natives by name (the "native" block's mention is Kotlin/Native,
  # which is not built here); the Skia build flags in skia-no-dng.patch stop it being built at all.
  edit_line "$skiko/skiko/build.gradle.kts" 'staticSkiaLibs("piex", "dng_sdk")' ''
  # These are not JetBrains' binaries, so they do not carry JetBrains' coordinates: every runtime and API publication, and
  # the dependencies between them in their POMs, take the group from this one constant.
  edit_line "$skiko/skiko/buildSrc/src/main/kotlin/org/jetbrains/skiko/build/utils/properties.kt" \
    'const val DEFAULT_GROUP_ID = "org.jetbrains.skiko"' 'const val DEFAULT_GROUP_ID = "io.github.barmal"'
}

fetch_skia() {
  git clone --quiet --depth 1 --branch "$SKIA_TAG" https://github.com/JetBrains/skia "$skia"
  git -C "$skia" apply --verbose "$here/skia-no-dng.patch"
}

# Inside ubuntu:20.04 (the image upstream builds Skia in): the packages a bare image lacks, upstream's own prepare script,
# then the build and the archive.
skia_linux_inside() {
  apt-get update -y
  apt-get install -y --no-install-recommends tzdata git curl ca-certificates unzip zip python3
  trust_checkouts
  if [ "$group" = linux-arm64 ]; then
    (cd "$skia" && ./tools/skia_release/prepare_linux_arm.sh)
  else
    (cd "$skia" && ./tools/skia_release/prepare_linux.sh)
  fi
  build_skia
  archive_skia
}

build_skia() {
  skia_flags
  for machine in "${machines[@]}"; do
    echo "::group::Build Skia for $os-$machine"
    (cd "$skia" && PATH="/usr/lib/binutils-2.26/bin:$PATH" python3 tools/skia_release/build.py \
      --skia-dir . --build-type Release --target "$os" --machine "$machine" "${flags[@]}")
    echo "::endgroup::"
  done
}

# What Skiko downloads for a stock build: headers and the static libraries, as one zip per target.
archive_skia() {
  archive_flags=()
  if [ "$os" != linux ]; then archive_flags+=(--enable-graphite-dawn); fi
  for machine in "${machines[@]}"; do
    echo "::group::Archive Skia for $os-$machine"
    (cd "$skia" && python3 tools/skia_release/archive.py --skia-dir . --version "$SKIA_TAG" \
      --build-type Release --target "$os" --machine "$machine" "${archive_flags[@]}")
    echo "::endgroup::"
  done
  mv "$skia"/Skia-*.zip "$zips/"
  ls -l "$zips"
}

# The windows-2022 image has no unzip; Skia's own build scripts already need Python there. Skiko's Linux build image is
# not known to have Python, and has unzip.
unpack_zip() {
  if [ "$os" = windows ]; then python3 -m zipfile -e "$1" "$2"; else unzip -q -o "$1" -d "$2"; fi
}

# Skiko takes the archives as one directory. On Windows its own unzip step drops the "lib" prefix some libraries carry.
unpack_skia() {
  rm -rf "$skia_dir"
  mkdir -p "$skia_dir"
  for zip in "$zips"/Skia-*.zip; do unpack_zip "$zip" "$skia_dir"; done
  if [ "$os" = windows ]; then
    for lib in "$skia_dir"/out/Release-windows-*/lib*.lib; do
      [ -e "$lib" ] || continue
      mv "$lib" "$(dirname "$lib")/$(basename "$lib" | sed 's/^lib//')"
    done
  fi
}

build_skiko() {
  trust_checkouts
  unpack_skia
  for machine in "${machines[@]}"; do
    titled_machine="$(tr '[:lower:]' '[:upper:]' <<<"${machine:0:1}")${machine:1}"
    target="${titled_os}${titled_machine}"
    echo "::group::Build the Skiko runtime jars for $os-$machine"
    # Core, ganesh and platform in one build from one Skia: ganesh and platform link against the core library's C++
    # symbols, so they must come from the same build. On Windows this publishes an ANGLE runtime too, which collect leaves
    # out.
    (cd "$skiko" && ./gradlew --no-daemon --stacktrace \
      -Pskia.dir="$skia_dir" \
      -Pskiko.awt.enabled=true \
      -Pskiko.arch="$machine" \
      -Pdeploy.release=true \
      -Pdeploy.version="$NATIVES_VERSION" \
      ":skiko:runtime-publications:publishSkikoJvmRuntime${target}PublicationToBuildRepoRepository" \
      ":skiko:runtime-publications:publishSkikoGaneshJvmRuntime${target}PublicationToBuildRepoRepository" \
      ":skiko:runtime-publications:publishSkikoPlatformJvmRuntime${target}PublicationToBuildRepoRepository")
    echo "::endgroup::"
  done
}

# The Kotlin classes Serenity compiles against, with the patched Bitmap. They hold no native code and do not depend on the
# platform, so the linux-x64 group builds them once; the runtime jars each group builds carry the natives.
build_skiko_api() {
  trust_checkouts
  unpack_skia
  echo "::group::Build the Skiko API jar"
  (cd "$skiko" && ./gradlew --no-daemon --stacktrace \
    -Pskia.dir="$skia_dir" \
    -Pskiko.awt.enabled=true \
    -Pskiko.arch="${machines[0]}" \
    -Pdeploy.release=true \
    -Pdeploy.version="$NATIVES_VERSION" \
    ":skiko:publishAwtPublicationToBuildRepoRepository")
  echo "::endgroup::"
}

collect() {
  mkdir -p "$out"
  repos="$(find "$skiko" -maxdepth 3 -type d -path '*/build/repo' -not -path '*/node_modules/*')"
  echo "Maven build repositories found: ${repos:-none}"
  [ "$(printf '%s\n' "$repos" | grep -c .)" -eq 1 ] || { echo "expected exactly one build/repo under $skiko" >&2; exit 1; }
  cp -R "$repos/." "$out/"
  # Skiko publishes ANGLE's Windows libraries beside its own platform runtime. They are a ready-made download, not built
  # here, and Serenity does not use them.
  find "$out" -type d -name 'skiko-platform-awt-runtime-angle-*' -prune -exec rm -rf {} +
  find "$out" -type f | sort
}

case "$phase" in
  fetch-skiko)       fetch_skiko ;;
  fetch-skia)        fetch_skia ;;
  skia-linux-inside) skia_linux_inside ;;
  skia)              build_skia; archive_skia ;;
  skiko)             build_skiko ;;
  skiko-api)         build_skiko_api ;;
  collect)           collect ;;
  all)               fetch_skiko; fetch_skia; build_skia; archive_skia; build_skiko; if [ "$group" = linux-x64 ]; then build_skiko_api; fi; collect ;;
  *) echo "unknown phase: $phase" >&2; exit 2 ;;
esac
