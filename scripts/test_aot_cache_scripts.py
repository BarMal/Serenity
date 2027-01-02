#!/usr/bin/env python3
"""Tests for scripts/train-aot-cache.sh and scripts/check-aot-cache.sh against a fake Linux app image:

    python3 -m unittest scripts.test_aot_cache_scripts -v

The fake launcher behaves like the JVM does with a JDK 25 AOT cache: a training run (-XX:AOTCacheOutput) writes the
cache, a later run opens it while the jar is older than the cache, and a missing or stale cache is ignored. Its
FAKE_* environment variables switch on the failure modes the scripts must catch.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from scripts import aot_headroom_pad

_SCRIPTS = Path(__file__).resolve().parent

_LAUNCHER = """\
#!/usr/bin/env bash
here="$(cd "$(dirname "$0")" && pwd)"
if [[ -d "$here/app" ]]; then appdir="$here/app"
elif [[ -d "$here/../lib/app" ]]; then appdir="$here/../lib/app"
else appdir="$here/../app"; fi
appdir="$(cd "$appdir" && pwd)"
cache="$appdir/serenity.aot"
options="${JAVA_TOOL_OPTIONS:-}"
home=""
[[ "$options" =~ -Duser[.]home=([^[:space:]]+) ]] && home="${BASH_REMATCH[1]}"
if [[ -n "${FAKE_RUN_LOG:-}" ]]; then
  documents=""
  for arg in "$@"; do [[ -f "$arg" ]] && documents="$documents ${arg##*.}"; done
  session=no
  [[ -n "$home" && -f "$home/.serenity/sessions/session.json" ]] && session=yes
  config=none
  [[ -n "$home" && -f "$home/.serenity/config.conf" ]] && config="$(cksum < "$home/.serenity/config.conf" | cut -d' ' -f1)"
  echo "options=$options args=$* documents=$documents session=$session config=$config" >> "$FAKE_RUN_LOG"
fi
if [[ -n "$home" && "$options" != *-XX:AOT* && "${FAKE_SAVES_NO_SESSION:-}" != 1 ]]; then
  mkdir -p "$home/.serenity/sessions" && echo "{}" > "$home/.serenity/sessions/session.json"
fi
[[ "${FAKE_HANGS:-}" == 1 ]] && sleep 30
if [[ "$options" =~ -XX:AOTCacheOutput=([^[:space:]]+) ]]; then
  if [[ "${FAKE_NO_JAVA_BINARY:-}" == 1 ]]; then
    echo "[error][aot] java.io.IOException: Cannot run program runtime/Contents/Home/bin/java: Exec failed, error: 2"
    exit 1
  fi
  [[ "${FAKE_WRITES_NO_CACHE:-}" == 1 ]] || echo "aot cache" > "${BASH_REMATCH[1]}"
elif [[ "$options" =~ -XX:AOTMode=record ]]; then
  [[ "$options" =~ -XX:AOTConfiguration=([^[:space:]]+) ]] && echo "recorded" > "${BASH_REMATCH[1]}"
  [[ "${FAKE_RECORD_FAILS:-}" == 1 ]] && exit 4
elif [[ "$options" =~ -XX:AOTMode=create ]]; then
  [[ "$options" =~ -XX:AOTConfiguration=([^[:space:]]+) ]] && [[ -f "${BASH_REMATCH[1]}" ]] || exit 5
  if [[ "${FAKE_DUMP_FAILS:-}" == 1 || ( "${FAKE_DUMP_FAILS_WITH_PAD:-}" == 1 && " $* " == *" SerenityAotHeadroomPad "* ) ]]; then
    echo "[2.272s][error][aot,heap] Cannot archive the sub-graph referenced from [Ljava.util.concurrent.ConcurrentHashMap\$Node; object (0x000000070cf6cca8) size 262160, skipped."
    exit 1
  fi
  if [[ "$options" =~ -Xlog:aot[+]map=info:file=([^:[:space:]]+) ]]; then
    map="${BASH_REMATCH[1]}"
    echo "[1.0s][info][aot,map       ] 0x00000007ff940000: @@ Object (0xfff28000) [Ljava.util.concurrent.ConcurrentHashMap\$Node; length: 2048" > "$map"
    echo "[1.0s][info][aot,map       ] 0x00000007ff950000: @@ Object (0xfff29000) [Ljava.util.concurrent.ConcurrentHashMap\$Node; length: ${FAKE_TABLE_SLOTS:-32768}" >> "$map"
    for ((key = 0; key < ${FAKE_TABLE_ENTRIES:-3}; key++)); do
      echo "[1.0s][info][aot,map       ] 0x00000007ff960030: @@ Object (0xfff2c006) jdk.internal.util.WeakReferenceKey" >> "$map"
    done
  fi
  [[ "$options" =~ -XX:AOTCache=([^[:space:]]+) ]] || exit 6
  [[ "${FAKE_WRITES_NO_CACHE:-}" == 1 ]] || echo "aot cache" > "${BASH_REMATCH[1]}"
  exit 0
elif [[ -f "$cache" && ! "$appdir/Serenity.jar" -nt "$cache" && "${FAKE_IGNORES_CACHE:-}" != 1 ]]; then
  [[ "$options" == *-Xlog:aot* ]] && echo "[0.010s][info][aot] Opened AOT cache $cache."
  [[ "${FAKE_ERRORS_ON_VALID:-}" == 1 ]] && echo "[0.011s][error][aot] something went wrong"
  if [[ "${FAKE_REJECTS_CACHE:-}" == 1 ]]; then
    echo "[0.047s][warning][aot] This file is not the one used while building the AOT cache: 'Serenity.jar', timestamp has changed"
    echo "[0.050s][error  ][aot] Unable to map shared spaces"
  fi
else
  [[ "${FAKE_FAILS_WITHOUT_CACHE:-}" == 1 ]] && { echo "Error occurred during initialization of VM"; exit 1; }
fi
echo SERENITY_SMOKE_READY
if [[ " $* " == *" --startup-probe "* ]]; then
  [[ -n "$home" && -f "$home/.serenity-startup-probe-home" ]] || { echo "not a marked home"; exit 7; }
  echo SERENITY_PROBE_INTERACTIVE
  if [[ "$options" =~ -Dserenity[.]probe[.]practice=([0-9]+) && "${FAKE_STOPS_TYPING:-}" != 1 ]]; then
    echo "SERENITY_PROBE_PRACTISED ${BASH_REMATCH[1]}"
  fi
fi
exit "${FAKE_EXIT:-0}"
"""

_CFG = """\
[Application]
app.classpath=$APPDIR/Serenity.jar

[JavaOptions]
java-options=-XX:+UseG1GC
java-options=-Djpackage.app-version=1.0.0
"""


def _make_image(directory: str, with_cache: bool = False, windows: bool = False, macos: bool = False) -> Path:
    """A Linux image (bin/Serenity, lib/app), a Windows one (Serenity.exe, app) or a macOS bundle (Contents/MacOS/Serenity,
    Contents/app)."""
    if macos:
        image = Path(directory) / "Serenity.app"
        appdir = image / "Contents" / "app"
        launcher = image / "Contents" / "MacOS" / "Serenity"
    elif windows:
        image = Path(directory) / "Serenity"
        appdir = image / "app"
        launcher = image / "Serenity.exe"
    else:
        image = Path(directory) / "Serenity"
        appdir = image / "lib" / "app"
        launcher = image / "bin" / "Serenity"
    appdir.mkdir(parents=True)
    launcher.parent.mkdir(parents=True, exist_ok=True)
    launcher.write_text(_LAUNCHER)
    launcher.chmod(0o755)
    (appdir / "Serenity.cfg").write_text(_CFG)
    jar = appdir / "Serenity.jar"
    jar.write_text("jar")
    os.utime(jar, (1_000_000, 1_000_000))
    if with_cache:
        (appdir / "serenity.aot").write_text("aot cache")
    return image


def _appdir(image: Path) -> Path:
    if image.suffix == ".app":
        return image / "Contents" / "app"
    return image / "app" if (image / "Serenity.exe").exists() else image / "lib" / "app"


def _run(script: str, image: Path, **fake: str) -> subprocess.CompletedProcess[str]:
    env = {**os.environ, **fake}
    return subprocess.run(
        ["bash", str(_SCRIPTS / script), str(image), "30"], capture_output=True, text=True, check=False, env=env
    )


def _run_from_parent(script: str, image: Path) -> subprocess.CompletedProcess[str]:
    """Runs the script the way the workflows do: from the checkout root, with the image given as a relative path."""
    return subprocess.run(
        ["bash", str(_SCRIPTS / script), image.name, "30"],
        capture_output=True, text=True, check=False, cwd=image.parent,
    )


class TrainAotCacheTest(unittest.TestCase):
    def test_writes_the_cache_and_points_the_launcher_at_it(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            result = _run("train-aot-cache.sh", image)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue((image / "lib" / "app" / "serenity.aot").is_file())
            cfg = (image / "lib" / "app" / "Serenity.cfg").read_text().splitlines()
            self.assertEqual(cfg.count("java-options=-XX:AOTCache=$APPDIR/serenity.aot"), 1)
            self.assertLess(cfg.index("[JavaOptions]"), cfg.index("java-options=-XX:AOTCache=$APPDIR/serenity.aot"))

    def test_accepts_a_relative_image_path(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            result = _run_from_parent("train-aot-cache.sh", image)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue((image / "lib" / "app" / "serenity.aot").is_file())

    def test_fails_when_the_training_run_writes_no_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            result = _run("train-aot-cache.sh", image, FAKE_WRITES_NO_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("did not write", result.stderr)
            self.assertNotIn("AOTCache", (image / "lib" / "app" / "Serenity.cfg").read_text())

    def test_fails_when_the_training_run_exits_non_zero(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("train-aot-cache.sh", _make_image(directory), FAKE_EXIT="3")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("status 3", result.stderr)

    def test_refuses_an_image_that_already_names_a_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            cfg = image / "lib" / "app" / "Serenity.cfg"
            cfg.write_text(cfg.read_text() + "java-options=-XX:AOTCache=$APPDIR/serenity.aot\n")
            result = _run("train-aot-cache.sh", image)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("already", result.stderr)


class TrainingRunTest(unittest.TestCase):
    """Training puts what the editor draws into the cache, not only the start page (#2422), and assembles the cache in
    a run of its own: assembled while the trained app exits, a larger cache held the exit past the editor's bounded
    quit, which halted it."""

    def _runs(self, **fake: str) -> list[str]:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            log = Path(directory) / "runs.log"
            result = _run("train-aot-cache.sh", image, FAKE_RUN_LOG=str(log), **fake)
            self.assertEqual(result.returncode, 0, result.stderr)
            return log.read_text().splitlines()

    def test_trains_a_linux_image_in_two_steps_after_a_launch_that_saves_a_session(self) -> None:
        runs = self._runs()
        self.assertEqual(len(runs), 3)
        self.assertNotIn("-XX:AOT", runs[0])
        self.assertIn("-XX:AOTMode=record", runs[1])
        self.assertIn("-XX:AOTMode=create", runs[2])
        self.assertNotIn("AOTCacheOutput", "".join(runs))

    def test_the_recording_run_restores_a_saved_session_and_opens_a_code_document_outside_safe_mode(self) -> None:
        prime, record = self._runs()[:2]
        self.assertIn("documents= md scala", prime)
        self.assertIn("session=no", prime)
        self.assertNotIn("--safe-mode", record)
        self.assertIn("documents= scala", record)
        self.assertIn("session=yes", record)

    def test_the_recording_run_practises_typing_and_the_others_do_not(self) -> None:
        prime, record, create = self._runs()
        self.assertIn("--startup-probe", record)
        self.assertIn("--gui", record)
        self.assertRegex(record, r"-Dserenity\.probe\.practice=[1-9][0-9]{2,}")
        for run in (prime, create):
            self.assertIn("--smoke-test", run)
            self.assertNotIn("serenity.probe.practice", run)

    def test_fails_when_the_recording_run_did_not_type_its_keys(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            result = _run("train-aot-cache.sh", image, FAKE_STOPS_TYPING="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("typed", result.stderr)
            self.assertFalse((_appdir(image) / "serenity.aot").exists())

    def test_every_run_has_a_home_of_its_own(self) -> None:
        homes = {run.split("-Duser.home=")[1].split()[0] for run in self._runs() if "-Duser.home=" in run}
        self.assertEqual(len(homes), 1)
        self.assertNotEqual(homes.pop(), str(Path.home()))

    def test_every_run_reads_the_checked_in_training_config(self) -> None:
        fixture = _SCRIPTS / "aot-training-config.conf"
        expected = subprocess.run(["cksum"], stdin=fixture.open("rb"), capture_output=True, check=True)
        checksum = expected.stdout.decode().split()[0]
        runs = self._runs()
        self.assertEqual([run.split("config=")[1] for run in runs], [checksum] * len(runs))

    def test_fails_when_the_launch_before_training_saves_no_session(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            result = _run("train-aot-cache.sh", image, FAKE_SAVES_NO_SESSION="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("saved no session", result.stderr)
            self.assertFalse((_appdir(image) / "serenity.aot").exists())


class WindowsLayoutTest(unittest.TestCase):
    """The Windows app image keeps its launcher at Serenity.exe and its jar and config in app/ (jpackage layout)."""

    def test_trains_a_windows_image_and_points_the_launcher_at_the_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, windows=True)
            result = _run("train-aot-cache.sh", image)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue((image / "app" / "serenity.aot").is_file())
            cfg = (image / "app" / "Serenity.cfg").read_text().splitlines()
            self.assertEqual(cfg.count("java-options=-XX:AOTCache=$APPDIR/serenity.aot"), 1)

    def test_training_a_windows_image_fails_when_no_cache_is_written(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, windows=True)
            result = _run("train-aot-cache.sh", image, FAKE_WRITES_NO_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("did not write", result.stderr)
            self.assertNotIn("AOTCache", (image / "app" / "Serenity.cfg").read_text())

    def test_refuses_an_image_that_still_names_an_appcds_archive(self) -> None:
        for option in ("-XX:SharedArchiveFile=$APPDIR/serenity.jsa", "-XX:+AutoCreateSharedArchive"):
            with self.subTest(option=option), tempfile.TemporaryDirectory() as directory:
                image = _make_image(directory, windows=True)
                cfg = image / "app" / "Serenity.cfg"
                cfg.write_text(cfg.read_text() + f"java-options={option}\n")
                result = _run("train-aot-cache.sh", image)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("AppCDS", result.stderr)
                self.assertNotIn("AOTCache", cfg.read_text())

    def test_checks_a_windows_image_and_leaves_it_as_found(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, with_cache=True, windows=True)
            jar = image / "app" / "Serenity.jar"
            result = _run("check-aot-cache.sh", image)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue((image / "app" / "serenity.aot").is_file())
            self.assertEqual(int(jar.stat().st_mtime), 1_000_000)

    def test_check_fails_a_windows_image_whose_cache_is_not_opened(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, with_cache=True, windows=True)
            result = _run("check-aot-cache.sh", image, FAKE_IGNORES_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Opened AOT cache", result.stderr)

    def test_an_image_with_no_launcher_is_not_an_app_image(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("train-aot-cache.sh", Path(directory))
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Not an app image", result.stderr)


class MacosBundleTrainingTest(unittest.TestCase):
    """The bundled macOS runtime has no bin/java, so -XX:AOTCacheOutput cannot fork the JVM that assembles the cache:
    a bundle is trained in two steps through its launcher (record, then create). Spike: #2522 comment 6625934280."""

    def test_trains_a_bundle_in_two_steps_and_points_the_launcher_at_the_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, macos=True)
            result = _run("train-aot-cache.sh", image, FAKE_NO_JAVA_BINARY="1")
            self.assertEqual(result.returncode, 0, result.stderr)
            appdir = _appdir(image)
            self.assertTrue((appdir / "serenity.aot").is_file())
            cfg = (appdir / "Serenity.cfg").read_text().splitlines()
            self.assertEqual(cfg.count("java-options=-XX:AOTCache=$APPDIR/serenity.aot"), 1)

    def test_leaves_no_recorded_configuration_in_the_bundle(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, macos=True)
            _run("train-aot-cache.sh", image)
            self.assertEqual(sorted(p.name for p in _appdir(image).iterdir()), ["Serenity.cfg", "Serenity.jar", "serenity.aot"])

    def test_fails_when_the_recording_run_fails(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, macos=True)
            result = _run("train-aot-cache.sh", image, FAKE_RECORD_FAILS="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("status 4", result.stderr)
            self.assertNotIn("AOTCache", (_appdir(image) / "Serenity.cfg").read_text())
            self.assertFalse((_appdir(image) / "serenity.aotconf").exists())

    def test_fails_when_assembling_writes_no_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, macos=True)
            result = _run("train-aot-cache.sh", image, FAKE_WRITES_NO_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("did not write", result.stderr)
            self.assertNotIn("AOTCache", (_appdir(image) / "Serenity.cfg").read_text())

    def test_refuses_a_bundle_that_already_names_a_cache(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, macos=True)
            cfg = _appdir(image) / "Serenity.cfg"
            cfg.write_text(cfg.read_text() + "java-options=-XX:AOTCache=$APPDIR/serenity.aot\n")
            result = _run("train-aot-cache.sh", image)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("already", result.stderr)

    def test_checks_a_bundle_and_leaves_it_as_found(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, with_cache=True, macos=True)
            jar = _appdir(image) / "Serenity.jar"
            result = _run("check-aot-cache.sh", image)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertTrue((_appdir(image) / "serenity.aot").is_file())
            self.assertEqual(int(jar.stat().st_mtime), 1_000_000)

    def test_check_fails_a_bundle_whose_cache_is_not_opened(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, with_cache=True, macos=True)
            result = _run("check-aot-cache.sh", image, FAKE_IGNORES_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Opened AOT cache", result.stderr)

    def test_a_directory_with_no_launcher_is_not_an_app_image(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("train-aot-cache.sh", Path(directory))
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Not an app image", result.stderr)


class TimeLimitTest(unittest.TestCase):
    """macOS has no timeout(1), so the scripts enforce the limit themselves; the launcher here hangs for 30 s."""

    def test_training_stops_a_launcher_that_outlives_the_limit(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            result = subprocess.run(
                ["bash", str(_SCRIPTS / "train-aot-cache.sh"), str(image), "2"],
                capture_output=True, text=True, check=False, env={**os.environ, "FAKE_HANGS": "1"}, timeout=20,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("timed out after 2s", result.stderr)

    def test_checking_stops_a_launcher_that_outlives_the_limit(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, with_cache=True)
            result = subprocess.run(
                ["bash", str(_SCRIPTS / "check-aot-cache.sh"), str(image), "2"],
                capture_output=True, text=True, check=False, env={**os.environ, "FAKE_HANGS": "1"}, timeout=20,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("timed out after 2s", result.stderr)


class CheckAotCacheTest(unittest.TestCase):
    def test_passes_an_image_whose_cache_opens_and_whose_fallbacks_start(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("check-aot-cache.sh", _make_image(directory, with_cache=True))
            self.assertEqual(result.returncode, 0, result.stderr)

    def test_accepts_a_relative_image_path(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run_from_parent("check-aot-cache.sh", _make_image(directory, with_cache=True))
            self.assertEqual(result.returncode, 0, result.stderr)

    def test_fails_when_the_valid_cache_is_not_opened(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("check-aot-cache.sh", _make_image(directory, with_cache=True), FAKE_IGNORES_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Opened AOT cache", result.stderr)

    def test_fails_when_the_valid_cache_logs_an_aot_error(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("check-aot-cache.sh", _make_image(directory, with_cache=True), FAKE_ERRORS_ON_VALID="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("[error][aot]", result.stderr)

    def test_fails_when_the_jvm_opens_the_cache_and_then_rejects_it(self) -> None:
        # JDK 25's own lines: once it has logged a warning, it pads every level to that width.
        with tempfile.TemporaryDirectory() as directory:
            result = _run("check-aot-cache.sh", _make_image(directory, with_cache=True), FAKE_REJECTS_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("[error  ][aot]", result.stderr)

    def test_fails_when_a_missing_cache_stops_the_app_starting(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("check-aot-cache.sh", _make_image(directory, with_cache=True), FAKE_FAILS_WITHOUT_CACHE="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("missing", result.stderr)

    def test_fails_when_there_is_no_cache_to_check(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _run("check-aot-cache.sh", _make_image(directory))
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("serenity.aot", result.stderr)

    def test_leaves_the_image_as_it_found_it(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory, with_cache=True)
            jar = image / "lib" / "app" / "Serenity.jar"
            _run("check-aot-cache.sh", image)
            self.assertTrue((image / "lib" / "app" / "serenity.aot").is_file())
            self.assertEqual(int(jar.stat().st_mtime), 1_000_000)


_FAKE_JAVAC = """\
#!/usr/bin/env bash
# Writes one class file for the source it is given into the -d directory.
out=""; source=""
while (( $# )); do
  case "$1" in -d) out="$2"; shift 2 ;; *) source="$1"; shift ;; esac
done
[[ -f "$source" ]] || exit 2
mkdir -p "$out" && echo "class" > "$out/$(basename "$source" .java).class"
"""

_FAKE_JAR = """\
#!/usr/bin/env bash
# jar cf JAR -C DIR . : writes the jar as a list of what DIR holds.
[[ "$1" == cf && "$3" == -C ]] || exit 2
ls "$4" > "$2"
"""


def _fake_jdk(directory: str) -> Path:
    """A JDK whose bin/java is the fake launcher, for scripts that build their own image around a jar."""
    jdk = Path(directory) / "jdk"
    (jdk / "lib" / "app").mkdir(parents=True)
    (jdk / "bin").mkdir()
    for name, text in (("java", _LAUNCHER), ("javac", _FAKE_JAVAC), ("jar", _FAKE_JAR)):
        tool = jdk / "bin" / name
        tool.write_text(text)
        tool.chmod(0o755)
    return jdk


def _check_trains(directory: str, **fake: str) -> subprocess.CompletedProcess[str]:
    jar = Path(directory) / "Serenity.jar"
    jar.write_text("jar")
    env = {**os.environ, "JAVA_HOME": str(_fake_jdk(directory)), **fake}
    env.pop("GITHUB_STEP_SUMMARY", None)
    return subprocess.run(
        ["bash", str(_SCRIPTS / "check-aot-trains.sh"), str(jar), "30"],
        capture_output=True, text=True, check=False, env=env,
    )


class AssemblyMapLogTest(unittest.TestCase):
    def test_asks_only_the_assembly_run_for_its_map_log_when_one_is_named(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            runs = Path(directory) / "runs.log"
            map_log = Path(directory) / "map.log"
            result = _run("train-aot-cache.sh", image, FAKE_RUN_LOG=str(runs), SERENITY_AOT_MAP_LOG=str(map_log))
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            logged = [line for line in runs.read_text().splitlines() if "-Xlog:aot+map" in line]
            self.assertEqual(len(logged), 1, runs.read_text())
            self.assertIn("-XX:AOTMode=create", logged[0])
            self.assertIn(f"file={map_log}", logged[0])

    def test_asks_for_no_map_log_by_default(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            runs = Path(directory) / "runs.log"
            env = {"FAKE_RUN_LOG": str(runs)}
            result = subprocess.run(
                ["bash", str(_SCRIPTS / "train-aot-cache.sh"), str(image), "30"],
                capture_output=True, text=True, check=False,
                env={k: v for k, v in {**os.environ, **env}.items() if k != "SERENITY_AOT_MAP_LOG"},
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertNotIn("-Xlog:aot+map", runs.read_text())


class WarmUpRoundsLeftOutOfRecordingTest(unittest.TestCase):
    def test_only_the_recorded_run_leaves_the_warm_up_rounds_out(self) -> None:
        # Every lambda the recorded launch links costs the cache's MethodType table room it is short of (#3321). The
        # warm-up still builds its throwaway editor there, but types nothing.
        with tempfile.TemporaryDirectory() as directory:
            image = _make_image(directory)
            runs = Path(directory) / "runs.log"
            result = _run("train-aot-cache.sh", image, FAKE_RUN_LOG=str(runs))
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            lines = runs.read_text().splitlines()
            recorded = [line for line in lines if "-XX:AOTMode=record" in line]
            self.assertEqual(len(recorded), 1, runs.read_text())
            self.assertIn("-Dserenity.warmup.rounds=0", recorded[0])
            self.assertNotIn("serenity.warmup.palette", recorded[0])
            self.assertNotIn("-Dserenity.warmup=", recorded[0])
            for line in lines:
                if "-XX:AOTMode=record" not in line:
                    self.assertNotIn("serenity.warmup", line)


class CheckAotTrainsTest(unittest.TestCase):
    def test_reports_the_method_type_table_against_the_size_that_doubles_it(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _check_trains(directory, FAKE_TABLE_ENTRIES="5", FAKE_TABLE_SLOTS="32768")
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("5 MethodTypes", result.stdout)
            self.assertIn("32768 slots", result.stdout)
            self.assertIn("24576", result.stdout)

    def test_fails_when_the_cache_cannot_be_assembled(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _check_trains(directory, FAKE_DUMP_FAILS="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Cannot archive", result.stdout + result.stderr)
            self.assertIn("could not be trained", result.stdout + result.stderr)
            # The usual cause, and what to do about it, so whoever trips it needn't rediscover them.
            self.assertIn("#3321", result.stderr)
            self.assertIn("-Dserenity.warmup.palette=false", result.stderr)

    def test_passes_when_a_hundred_more_lambdas_still_fit(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = _check_trains(directory)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("100 more start-up lambdas still fit", result.stdout)

    def test_fails_when_a_hundred_more_lambdas_would_not_fit(self) -> None:
        # The cache still trains, but the next feature that adds a handful of lambdas to start-up would break it: the
        # count archived is a floor under what decides it, so only training with more linked shows the margin (#3321).
        with tempfile.TemporaryDirectory() as directory:
            result = _check_trains(directory, FAKE_DUMP_FAILS_WITH_PAD="1")
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("fewer than 100", result.stderr)
            self.assertIn("65536 slots", result.stderr)
            self.assertIn("#3321", result.stderr)
            self.assertNotIn("still fit", result.stdout)

    def test_the_padded_training_links_the_pad_before_the_app_in_every_run(self) -> None:
        # The recording and the assembly must see the same classpath, or the JVM refuses the recording.
        with tempfile.TemporaryDirectory() as directory:
            runs = Path(directory) / "runs.log"
            result = _check_trains(directory, FAKE_RUN_LOG=str(runs))
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            lines = runs.read_text().splitlines()
            padded = [line for line in lines if " SerenityAotHeadroomPad " in line]
            plain = [line for line in lines if " Main " in line]
            self.assertEqual(len(padded), 3, runs.read_text())
            self.assertEqual(len(plain), 3, runs.read_text())
            classpath = re.compile(r"-cp /\S+/padded/Serenity/lib/app/Serenity\.jar:/\S+/padded/Serenity/lib/app/headroom-pad\.jar SerenityAotHeadroomPad ")
            self.assertTrue(all(classpath.search(line) for line in padded), runs.read_text())
            self.assertFalse(any("headroom-pad.jar" in line for line in plain), runs.read_text())
            self.assertTrue(any("-XX:AOTMode=create" in line for line in padded), runs.read_text())

    def test_fails_without_a_jar(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            result = subprocess.run(
                ["bash", str(_SCRIPTS / "check-aot-trains.sh"), str(Path(directory) / "missing.jar")],
                capture_output=True, text=True, check=False,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("missing.jar", result.stderr)


class HeadroomPadTest(unittest.TestCase):
    """The pad scripts/check-aot-trains.sh links ahead of the app to show the intern table still has room (#3321)."""

    def test_has_as_many_lambdas_as_asked_each_with_a_signature_of_its_own(self) -> None:
        # A lambda whose signature another already has adds few MethodTypes, so it would measure less room than a
        # feature's lambdas take.
        source = aot_headroom_pad.source(100)
        captures = re.findall(r"keep\[\d+\] = \(Function<Object, Object>\) x -> java\.util\.Objects\.hash\(([^)]*)\)", source)
        self.assertEqual(len(captures), 100)
        signatures = re.findall(r"\{ ((?:[\w.]+ c\d+_\d+ = \([\w.]+\) zero\(\"[\w.]+\"\); )+)keep", source)
        kinds = [tuple(re.findall(r"([\w.]+) c\d+_\d+ =", declarations)) for declarations in signatures]
        self.assertEqual(len(kinds), 100)
        self.assertEqual(len(set(kinds)), 100)

    def test_refuses_more_lambdas_than_it_has_signatures_for(self) -> None:
        with self.assertRaises(ValueError):
            aot_headroom_pad.source(aot_headroom_pad.MAX_LAMBDAS + 1)

    def test_compiles_links_every_lambda_and_hands_the_arguments_to_main(self) -> None:
        javac = shutil.which("javac", path=str(Path(os.environ["JAVA_HOME"]) / "bin")) if "JAVA_HOME" in os.environ else None
        javac = javac or shutil.which("javac")
        self.assertIsNotNone(javac, "a JDK's javac is needed to compile the pad")
        bin_dir = Path(str(javac)).parent
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            (work / "SerenityAotHeadroomPad.java").write_text(aot_headroom_pad.source(100))
            (work / "Main.java").write_text(
                'public final class Main { public static void main(String[] a) { System.out.println("main " + String.join(" ", a)); } }\n'
            )
            env = {k: v for k, v in os.environ.items() if k not in ("JAVA_TOOL_OPTIONS", "_JAVA_OPTIONS")}
            compiled = subprocess.run(
                [str(javac), "-d", str(work / "classes"), str(work / "SerenityAotHeadroomPad.java"), str(work / "Main.java")],
                capture_output=True, text=True, check=False, env=env,
            )
            self.assertEqual(compiled.returncode, 0, compiled.stderr)
            dumped = subprocess.run(
                [str(bin_dir / "javap"), "-c", "-p", "-cp", str(work / "classes"), "SerenityAotHeadroomPad"],
                capture_output=True, text=True, check=False, env=env,
            )
            self.assertEqual(dumped.stdout.count("invokedynamic"), 100, dumped.stderr)
            ran = subprocess.run(
                [str(bin_dir / "java"), "-cp", str(work / "classes"), "SerenityAotHeadroomPad", "--smoke-test", "x"],
                capture_output=True, text=True, check=False, env=env,
            )
            self.assertEqual(ran.returncode, 0, ran.stderr)
            self.assertEqual(ran.stdout.strip(), "main --smoke-test x")
            self.assertEqual(ran.stderr.strip(), "")


if __name__ == "__main__":
    unittest.main()
