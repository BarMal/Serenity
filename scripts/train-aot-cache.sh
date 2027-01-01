#!/usr/bin/env bash
# Writes the JDK 25 AOT cache of a Linux or Windows app image or a macOS bundle and points its launcher at it: scripts/train-aot-cache.sh
# dist/Serenity [timeout-seconds]. A launch that draws the start page of a saved session, then types into a code document, records
# what start-up and the editor load and link, and a second launcher run assembles the cache from that recording. The launcher option is added only
# afterwards because the JVM refuses -XX:AOTCache for a file that does not exist yet. Train a bundle before signing it. Run under xvfb-run on a headless Linux
# box; scripts/check-aot-cache.sh then verifies the result.
#
# --window-host=swing|sdl3 trains that window host; left out, the launcher opens its default one. The cache holds what
# the trained launch loaded, and the window host is a large part of it: either host starts 100 ms and more slower on a
# cache trained on the other, so train the host that ships. An image without a bundled libSDL3 is given one with
# --sdl3-library=DIR. SDL on Linux opens a Wayland window, so an sdl3 training run without a Wayland session runs
# itself under ci/sdl3/with-sway.sh (or the command SERENITY_WAYLAND_SESSION names).
set -euo pipefail

usage="usage: $0 path/to/app-image [timeout-seconds] [--window-host=swing|sdl3] [--sdl3-library=DIR]"
window_host=""
sdl3_library=""
positional=()
for argument in "$@"; do
  case "$argument" in
    --window-host=*) window_host="${argument#--window-host=}" ;;
    --sdl3-library=*) sdl3_library="${argument#--sdl3-library=}" ;;
    *) positional+=("$argument") ;;
  esac
done
case "$window_host" in
  "" | swing | sdl3) ;;
  *) echo "Unknown window host '$window_host'; expected swing or sdl3." >&2; exit 1 ;;
esac
if [[ "$window_host" == sdl3 && "$(uname -s)" == Linux && -z "${WAYLAND_DISPLAY:-}" ]]; then
  session="${SERENITY_WAYLAND_SESSION:-$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/../ci/sdl3/with-sway.sh}"
  exec "$session" bash "${BASH_SOURCE[0]}" "$@"
fi

image="${positional[0]:?$usage}"
limit="${positional[1]:-120}"
image="$(cd "$image" 2>/dev/null && pwd)" || { echo "No such app image: ${positional[0]}" >&2; exit 1; }
source "$(dirname "${BASH_SOURCE[0]}")/aot-image-layout.sh"
cfg="$appdir/Serenity.cfg"
cache="$appdir/serenity.aot"
recording="$appdir/serenity.aotconf"
option='java-options=-XX:AOTCache=$APPDIR/serenity.aot'

if [[ ! -f "$cfg" ]]; then
  echo "Not an app image: $image has no $cfg" >&2
  exit 1
fi
if grep -Eq 'SharedArchiveFile|AutoCreateSharedArchive' "$cfg"; then
  echo "$cfg still sets the AppCDS options, which the JVM refuses beside -XX:AOTCache; build the image without them." >&2
  exit 1
fi
if grep -q 'AOTCache' "$cfg"; then
  echo "$cfg already names an AOT cache; train a freshly built image." >&2
  exit 1
fi

work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir" "$recording"' EXIT

# Training opens a code document, so what the editor draws is in the cache and not only the start page (#2422). It is
# written here, and every run is given a home in this directory (user.home, which config and session resolve from), so
# nothing outside it is read or changed.
document="$work_dir/Training.scala"
# Keys the recorded run types into it. The cache keeps the JVM's profiles of what ran, so a keystroke is compiled well
# from the start instead of after thousands of them: 3000 took a key's median from 12.1 to 8.3 ms, 1000 to 8.9, 300 to
# 10.0 (4 cores, prose the training never saw).
practice_keys=3000
printf 'package training\n\nimport scala.concurrent.duration.{DurationInt, FiniteDuration}\n\n' >"$document"
for n in 1 2 3 4 5 6 7 8 9 10 11 12; do
  cat >>"$document" <<SCALA
/** A sample of the shapes code takes, number $n of several: a case class, its companion, a match, a for-comprehension
  * and a line long enough to wrap, so the editor lays out, measures and draws what it would for a real source file.
  */
final case class Sample$n(name: String, weight: Int, tags: List[String] = Nil):
  def heavier(other: Sample$n): Boolean = weight >= other.weight && name != other.name
  def label: String = s"\$name (\$weight)" // => a label, <= its parts, -> nothing else
  def describe: String = tags.map(_.trim).filter(_.nonEmpty).mkString("[", ", ", "]") + " weighs " + weight.toString + " units, which is more than enough for a line this long to wrap"

object Sample$n:
  val all: List[Sample$n] = List(Sample$n("left", 1), Sample$n("right", 2, List("a", "b")))
  def heaviest: Option[Sample$n] = all.sortBy(-_.weight).headOption
  def named(name: String): Either[String, Sample$n] =
    all.find(_.name == name).toRight(s"no sample named \$name")
  def classify(sample: Sample$n): String = sample match
    case s if s.weight > 1 => "heavy"
    case s if s.tags.isEmpty => "plain"
    case _ => "light"
  def total: Int = (for s <- all if s.weight != 0 yield s.weight).sum
  val timeout: FiniteDuration = 250.millis

SCALA
done

# The recorded run is the launch a returning user makes: it reads a config and restores a session, which an earlier
# launch saved with a note and the training document open. A safe-mode run reads neither, and a launch that restores a
# session from a cache trained in safe mode loaded over a thousand classes outside it (#2422).
home="$work_dir/home"
note="$home/Notes.md"
mkdir -p "$home"
printf '# Notes\n\n' >"$note"
for n in $(seq 1 60); do
  printf 'Note %d: a paragraph of prose long enough to wrap across a line of a typical window, as notes do.\n\n' "$n" >>"$note"
done

# A returning user's launch reads their config file, and the first parse, the migration steps and the hotkey and summon
# settling it drives are a large part of start-up. A home without one trains none of that, so every run starts from the
# same checked-in file: a whole file as the app writes it, one version old, with a hotkey and the summon keys changed.
# Every setting that changes what the editor does or draws stays at its default: training on a non-default one (word
# wrap off, say) trains that path in place of the default every launch without a config file takes.
training_config="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/aot-training-config.conf"

# Lets --startup-probe type here outside safe mode (StartupProbe.IsolatedHomeMarker).
touch "$home/.serenity-startup-probe-home"

# Runs the launcher once with the given JVM options and launch flag in the training home; reports how it ended, and
# fails when it did not exit cleanly.
training_run() {
  local name="$1" options="$2" launch="$3" status=0
  shift 3
  options="${sdl3_library:+-Dserenity.sdl3.library.path=$sdl3_library }$options"
  mkdir -p "$home/.serenity"
  cp "$training_config" "$home/.serenity/config.conf"
  (cd "$work_dir" && unset XDG_CONFIG_HOME XDG_STATE_HOME XDG_DATA_HOME XDG_CACHE_HOME &&
    export HOME="$home" USERPROFILE="$home" JAVA_TOOL_OPTIONS="-Duser.home=$home${options:+ $options}" &&
    run_limited "$limit" "$launcher" ${window_host:+"--window-host=$window_host"} "$launch" "$@") \
    >"$work_dir/$name.log" 2>&1 || status=$?
  if (( status == 124 )); then
    cat "$work_dir/$name.log" >&2
    echo "The training run timed out after ${limit}s." >&2
    exit 1
  fi
  if (( status != 0 )); then
    cat "$work_dir/$name.log" >&2
    echo "The training run exited with status $status." >&2
    exit 1
  fi
}

# Two runs, record then create. -XX:AOTCacheOutput would assemble the cache inside the trained app's exit, where it
# counts against the editor's bounded quit: the larger cache an editor adds held that exit past the bound, and the
# watchdog halted it. A macOS bundle's runtime has no bin/java for that option to fork anyway (#2522 comment 6625934280).
training_run prime "" --smoke-test "$note" "$document"
if ! compgen -G "$home/.serenity/sessions/*.json" >/dev/null; then
  cat "$work_dir/prime.log" >&2
  echo "The launch before training saved no session in $home/.serenity/sessions." >&2
  exit 1
fi
# A launch that practises typing draws the start page before it opens its document, so the cache knows both
# (StartupProbe.startsOnStartPage). --gui is what the app does anyway; it is there so that parsing a flag is recorded.
# This launch alone runs none of the warm-up's rounds: every lambda it links costs the cache's MethodType table room it
# is short of, and the rounds' were about 760 of its entries (#3321, scripts/check-aot-trains.sh). The warm-up's throwaway
# editor is still built and recorded; the practice keys still record typing, and every real launch runs every round.
training_run record "-XX:AOTMode=record -XX:AOTConfiguration=$recording -Dserenity.probe.practice=$practice_keys -Dserenity.warmup.rounds=0" \
  --startup-probe --gui "$document"
if ! grep -q "^SERENITY_PROBE_PRACTISED $practice_keys" "$work_dir/record.log"; then
  cat "$work_dir/record.log" >&2
  echo "The recorded launch never typed its $practice_keys keys, so the cache would not know typing." >&2
  exit 1
fi
# SERENITY_AOT_MAP_LOG names a file for the assembly run's map of what it archived, which scripts/check-aot-trains.sh reads.
map_log="${SERENITY_AOT_MAP_LOG:+ -Xlog:aot+map=info:file=$SERENITY_AOT_MAP_LOG::filecount=0}"
training_run create "-XX:AOTMode=create -XX:AOTConfiguration=$recording -XX:AOTCache=$cache$map_log" --smoke-test "$document"

if [[ ! -s "$cache" ]]; then
  cat "$work_dir"/*.log >&2
  echo "The training run did not write $cache." >&2
  exit 1
fi

tmp_cfg="$work_dir/Serenity.cfg"
awk -v option="$option" '{ print } /^\[JavaOptions\]$/ { print option }' "$cfg" >"$tmp_cfg"
cat "$tmp_cfg" >"$cfg"

echo "AOT cache written: $(du -h "$cache" | cut -f1) at $cache"
