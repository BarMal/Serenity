#!/usr/bin/env bash
# Writes the JDK 25 AOT cache of a Linux or Windows app image or a macOS bundle and points its launcher at it: scripts/train-aot-cache.sh
# dist/Serenity [timeout-seconds]. A --smoke-test run opening a code document records what start-up and the editor
# load and link, and a second launcher run assembles the cache from that recording. The launcher option is added only
# afterwards because the JVM refuses -XX:AOTCache for a file that does not exist yet. Train a bundle before signing it. Run under xvfb-run on a headless Linux
# box; scripts/check-aot-cache.sh then verifies the result.
set -euo pipefail

image="${1:?usage: $0 path/to/app-image [timeout-seconds]}"
limit="${2:-120}"
image="$(cd "$image" 2>/dev/null && pwd)" || { echo "No such app image: ${1}" >&2; exit 1; }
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
# written here and the run is in safe mode, so nothing outside this directory is read or changed.
document="$work_dir/Training.scala"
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

# Runs the launcher once with the given JVM options; reports how it ended, and fails when it did not exit cleanly.
training_run() {
  local name="$1" options="$2" status=0
  (cd "$work_dir" && export JAVA_TOOL_OPTIONS="$options" && run_limited "$limit" "$launcher" --smoke-test --safe-mode "$document") \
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
training_run record "-XX:AOTMode=record -XX:AOTConfiguration=$recording"
training_run create "-XX:AOTMode=create -XX:AOTConfiguration=$recording -XX:AOTCache=$cache"

if [[ ! -s "$cache" ]]; then
  cat "$work_dir"/*.log >&2
  echo "The training run did not write $cache." >&2
  exit 1
fi

tmp_cfg="$work_dir/Serenity.cfg"
awk -v option="$option" '{ print } /^\[JavaOptions\]$/ { print option }' "$cfg" >"$tmp_cfg"
cat "$tmp_cfg" >"$cfg"

echo "AOT cache written: $(du -h "$cache" | cut -f1) at $cache"
