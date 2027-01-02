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
# three quarters of its slots at once, counting MethodTypes it made only in passing, which it never clears. Of those,
# linking a lambda makes one naming that lambda's own class (InnerClassLambdaMetafactory.buildCallSite's constructor
# handle), so the peak is the MethodTypes archived plus the lambda classes archived, to within about 40 in the trainings
# measured (#3321). The check prints the room that leaves and fails below 200, about 100 start-up lambdas.
set -euo pipefail

jar="${1:?usage: $0 path/to/Serenity.jar [timeout-seconds]}"
limit="${2:-120}"
# Room, in MethodTypes, the intern table must still have before it doubles: a start-up lambda costs about two.
least_room=200
if [[ ! -f "$jar" ]]; then
  echo "No such jar: $jar" >&2
  exit 1
fi
jar="$(cd "$(dirname "$jar")" && pwd)/$(basename "$jar")"
java="${JAVA_HOME:+$JAVA_HOME/bin/}java"

work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir"' EXIT
image="$work_dir/Serenity"
mkdir -p "$image/bin" "$image/lib/app"
cp "$jar" "$image/lib/app/Serenity.jar"
printf '[Application]\napp.classpath=$APPDIR/Serenity.jar\napp.mainclass=Main\n\n[JavaOptions]\njava-options=--enable-native-access=ALL-UNNAMED\n' \
  >"$image/lib/app/Serenity.cfg"
cat >"$image/bin/Serenity" <<LAUNCHER
#!/usr/bin/env bash
exec "$java" --enable-native-access=ALL-UNNAMED -cp "\$(cd "\$(dirname "\$0")/../lib/app" && pwd)/Serenity.jar" Main "\$@"
LAUNCHER
chmod +x "$image/bin/Serenity"

map_log="$work_dir/aot-map.log"
if ! SERENITY_AOT_MAP_LOG="$map_log" "$(dirname "${BASH_SOURCE[0]}")/train-aot-cache.sh" "$image" "$limit"; then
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
lambdas="$({ grep -oE 'java\.lang\.String "[^"]*\$\$Lambda/0x[0-9a-f]+"' "$map_log" || true; } | sort -u | wc -l | tr -d ' ')"
doubling=$((slots * 3 / 4))
room=$((doubling - entries - lambdas))
report="AOT cache trains: ${entries} MethodTypes and ${lambdas} lambda classes archived in a ${slots} slots intern table, which doubles past ${doubling} at once in assembly, counting one passing MethodType per lambda; 65536 slots cannot be archived. Room left: ${room}."
echo "$report"
if [[ -n "${GITHUB_STEP_SUMMARY:-}" ]]; then
  echo "$report" >>"$GITHUB_STEP_SUMMARY"
fi
if (( room < least_room )); then
  cat >&2 <<MESSAGE
The AOT cache trains, but with fewer than $least_room MethodTypes of room, about 100 more start-up lambdas, before the
JDK's MethodType intern table doubles to 65536 slots, whose 262160-byte node array the archive cannot hold. The next
change that adds lambdas to start-up or training would break the packaged builds' start-up cache (#3321). Keep the new
work out of the recorded training launch (scripts/train-aot-cache.sh, StartupWarmUp), or cut lambdas that start-up
reaches: each costs about two MethodTypes.
MESSAGE
  exit 1
fi
