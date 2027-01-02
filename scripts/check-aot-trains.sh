#!/usr/bin/env bash
# Trains the JDK 25 AOT cache from an assembled jar as the packages do, and fails when it cannot be assembled:
# scripts/check-aot-trains.sh target/scala-*/Serenity.jar [timeout-seconds]. Run under xvfb-run on a headless Linux box.
#
# The packages train only in their own workflows, so a change that broke training went unseen until a nightly (#3271).
# The jar runs from a stand-in image whose launcher is this JDK's java, which trains to the same result as a jpackage
# image without building one.
#
# What usually breaks is the JDK's MethodType intern table. Assembly archives it, and the archive refuses any object of
# 256 KB or more, which its node array becomes on doubling from 32768 to 65536 slots. It doubles once assembly holds
# three quarters of its slots at once, counting MethodTypes it made only in passing, which it never clears. Every
# lambda training reaches adds a few, so the report gives the entries archived against that point; the count archived
# is a floor under the peak that decides it, and the real limit sat near 16,500 archived when master archived 15,481.
# So the check trains a second time with a pad of lambdas linked ahead of the app (scripts/aot_headroom_pad.py), and
# fails when that no longer fits: a change then finds out at PR time that it spent the last of the room (#3321).
set -euo pipefail

jar="${1:?usage: $0 path/to/Serenity.jar [timeout-seconds]}"
limit="${2:-120}"
if [[ ! -f "$jar" ]]; then
  echo "No such jar: $jar" >&2
  exit 1
fi
jar="$(cd "$(dirname "$jar")" && pwd)/$(basename "$jar")"
java="${JAVA_HOME:+$JAVA_HOME/bin/}java"

scripts="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# Lambdas, each with a signature of its own, that must still fit beside start-up's.
headroom_lambdas=100

work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir"' EXIT

# Writes a stand-in image at $1 whose launcher runs main class $2, with the jars after it added to the classpath.
stand_in_image() {
  local image="$1" main="$2" classpath='$(cd "$(dirname "$0")/../lib/app" && pwd)/Serenity.jar' extra
  shift 2
  mkdir -p "$image/bin" "$image/lib/app"
  cp "$jar" "$image/lib/app/Serenity.jar"
  for extra in "$@"; do
    cp "$extra" "$image/lib/app/"
    classpath="$classpath:"'$(cd "$(dirname "$0")/../lib/app" && pwd)/'"$(basename "$extra")"
  done
  printf '[Application]\napp.classpath=$APPDIR/Serenity.jar\napp.mainclass=Main\n\n[JavaOptions]\njava-options=--enable-native-access=ALL-UNNAMED\n' \
    >"$image/lib/app/Serenity.cfg"
  printf '#!/usr/bin/env bash\nexec "%s" --enable-native-access=ALL-UNNAMED -cp "%s" %s "$@"\n' "$java" "$classpath" "$main" \
    >"$image/bin/Serenity"
  chmod +x "$image/bin/Serenity"
}

image="$work_dir/Serenity"
stand_in_image "$image" Main

map_log="$work_dir/aot-map.log"
if ! SERENITY_AOT_MAP_LOG="$map_log" "$scripts/train-aot-cache.sh" "$image" "$limit"; then
  cat >&2 <<MESSAGE
The AOT cache could not be trained from $jar: see the training output above.
If it says "Cannot archive the sub-graph referenced from [Ljava.util.concurrent.ConcurrentHashMap\$Node; ... size 262160",
this change made start-up or training reach too many lambdas: the MethodType intern table outgrew what the JDK can
archive, and the margin was only 100 to 200 lambdas (#3321). The quick fix is to keep the new work out of the recorded
training launch, as -Dserenity.warmup.palette=false does for the palette (scripts/train-aot-cache.sh, StartupWarmUp);
cutting lambdas start-up reaches is the lasting one (#3321).
MESSAGE
  exit 1
fi

entries="$(grep -cE '@@ Object \(0x[0-9a-f]+\) jdk\.internal\.util\.WeakReferenceKey$' "$map_log" || true)"
slots="$(grep -E '@@ Object \(0x[0-9a-f]+\) \[Ljava\.util\.concurrent\.ConcurrentHashMap\$Node; length: [0-9]+$' "$map_log" |
  awk '{ print $NF }' | sort -n | tail -1)"
if [[ -z "$slots" ]]; then
  echo "The assembly map in $map_log names no MethodType intern table." >&2
  exit 1
fi
report="AOT cache trains: ${entries} MethodTypes archived in a ${slots} slots intern table, which doubles past $((slots * 3 / 4)) at once in assembly; 65536 slots cannot be archived."
echo "$report"
if [[ -n "${GITHUB_STEP_SUMMARY:-}" ]]; then
  echo "$report" >>"$GITHUB_STEP_SUMMARY"
fi

pad_dir="$work_dir/pad"
mkdir -p "$pad_dir/classes"
python3 "$scripts/aot_headroom_pad.py" "$headroom_lambdas" "$pad_dir/SerenityAotHeadroomPad.java"
"${JAVA_HOME:+$JAVA_HOME/bin/}javac" -d "$pad_dir/classes" "$pad_dir/SerenityAotHeadroomPad.java"
"${JAVA_HOME:+$JAVA_HOME/bin/}jar" cf "$pad_dir/headroom-pad.jar" -C "$pad_dir/classes" .
padded="$work_dir/padded/Serenity"
stand_in_image "$padded" SerenityAotHeadroomPad "$pad_dir/headroom-pad.jar"
if ! "$scripts/train-aot-cache.sh" "$padded" "$limit" >"$work_dir/padded.log" 2>&1; then
  cat "$work_dir/padded.log" >&2
  if grep -q 'Cannot archive the sub-graph' "$work_dir/padded.log"; then
    cat >&2 <<MESSAGE
The AOT cache trains, but fewer than $headroom_lambdas more start-up lambdas would fit: trained again with a pad of
$headroom_lambdas lambdas linked ahead of the app, the JDK's MethodType intern table doubled to 65536 slots, whose
262160-byte node array the archive cannot hold. The next change that adds lambdas to start-up or training would break
the packaged builds' start-up cache (#3321). Keep the new work out of the recorded training launch
(scripts/train-aot-cache.sh, StartupWarmUp), or cut lambdas that start-up reaches.
MESSAGE
  else
    echo "The AOT cache could not be trained with the headroom pad linked: see the training output above." >&2
  fi
  exit 1
fi
headroom="AOT cache trains with headroom: $headroom_lambdas more start-up lambdas still fit, each with a signature of its own."
echo "$headroom"
if [[ -n "${GITHUB_STEP_SUMMARY:-}" ]]; then
  echo "$headroom" >>"$GITHUB_STEP_SUMMARY"
fi
