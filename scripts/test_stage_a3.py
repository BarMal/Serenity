#!/usr/bin/env python3
"""Tests for bench/stage-a3.sh, the SDL3 key-to-swap comparison in one command, against stand-ins for the JVM, the typing
tools and the compositor:

    python3 -m unittest scripts.test_stage_a3 -v
"""

from __future__ import annotations

import functools
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

_BENCH = Path(__file__).resolve().parent.parent / "bench"

_LATENCY = (
    "[LATENCY] summary backend=%s presented=paint-end window=5.0s keys=48 unpainted=0 painted_by canvas=48 | "
    "render p50=9.00 p95=20.00 | total p50=17.00 p95=58.00 | key_to_screen p50=18.00 p95=60.00 ms"
)

# The SDL3 benchmark (`-cp`) says its window, waits for the typing and prints its rows; otherwise it is the app.
_JAVA = """\
#!/usr/bin/env bash
if [[ "$1" == -version ]]; then echo 'openjdk version "25.0.5" 2026-10-20' >&2; exit 0; fi
echo "java $*" >> "$WORK/calls"
if [[ " $* " == *" -cp "* ]]; then
  swap="$(grep -oE 'sdl3.swap=[01]' <<<"$*" | cut -d= -f2)"
  echo "[sdl3-key] header driver=wayland renderer=x window=${SDL_PX}px scale=2.0 injector=compositor keys=200 warmup=40"
  echo "Serenity render benchmark" > "$WORK/focused"
  echo "[sdl3-key] waiting for 240 typed characters in the window (warm-up included)"
  until [[ -e "$WORK/typed" ]]; do /bin/sleep 0.02; done
  rm "$WORK/typed"
  echo "[sdl3-key] swap_interval=$swap keys sent=200 shown=200 unpainted=0 frames=201 render_fps_target=60"
  if [[ -n "${SDL_FAULT:-}" ]]; then echo "[sdl3-key] $SDL_FAULT"; fi
  echo "[sdl3-key] swap_interval=$swap key_to_swap p50=33.63 p95=49.26 max=59.89 n=200"
  echo "[sdl3-key] swap_interval=$swap render p50=22.51 p95=34.12 max=46.89 n=200"
  exit 0
fi
for arg in "$@"; do case "$arg" in -Duser.home=*) home="${arg#-Duser.home=}";; --renderer=*) backend="${arg#--renderer=}";; esac; done
mkdir -p "$home/.local/state/serenity"
{ echo "Initial render completed, starting main loop"
  echo "[FRAME] backend=$backend window=5.0s | render p50=2.00 p95=3.00 max=4.00 n=10 ms | input-to-paint p50=1.00 p95=2.00 max=3.00 n=10 ms"
  printf '%s\\n' "$LATENCY" | sed "s/%s/$backend/"
} > "$home/.local/state/serenity/serenity.log"
until [[ -e "$WORK/typed" ]]; do /bin/sleep 0.02; done
for ((i = 0; i < $(cat "$WORK/typed") - ${SWING_LOST:-0}; i++)); do
  echo "[LATENCY] seq=$i when_to_edt=0 render=9.00 total=20.00 ms"
done >> "$home/.local/state/serenity/serenity.log"
rm "$WORK/typed"
exec /bin/sleep 600
"""
_XDOTOOL = """\
#!/usr/bin/env bash
echo "xdotool $*" >> "$WORK/calls"
case "$1" in
  search) echo 4194311 ;;
  getwindowname) echo Serenity; echo Serenity > "$WORK/focused" ;;
  getwindowgeometry) echo "Window 4194311"; echo "  Position: 0,27 (screen: 0)"; echo "  Geometry: $SWING_PX" ;;
esac
"""
_WTYPE = """\
#!/usr/bin/env bash
echo "wtype $*" >> "$WORK/calls"
text="${@: -1}"
echo "${#text}" > "$WORK/typed.new"
mv "$WORK/typed.new" "$WORK/typed"
/bin/sleep 0.5
"""
_HYPRCTL = (
    "#!/usr/bin/env bash\n"
    'if [[ "$*" == "activewindow -j" ]]; then echo "{\\"title\\": \\"${FOCUSED:-$(cat "$WORK/focused")}\\"}"; fi\n'
)


class StageA3Test(unittest.TestCase):
    @classmethod
    @functools.cache
    def _good_run(cls) -> tuple[subprocess.CompletedProcess[str], str]:
        """The whole script with nothing wrong, which takes long enough to be run only once."""
        return cls._run()

    @classmethod
    def _run(cls, **environment: str) -> tuple[subprocess.CompletedProcess[str], str]:
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            shutil.copytree(_BENCH, work / "bench")
            (work / "bench" / "lorem-bench.txt").write_text("lorem\n")
            tools = work / "bin"
            tools.mkdir()
            for name, body in {
                "java": _JAVA,
                "xdotool": _XDOTOOL,
                "wtype": _WTYPE,
                "hyprctl": _HYPRCTL,
                "wmctrl": "#!/usr/bin/env bash\n",
                "sleep": "#!/usr/bin/env bash\nexec /bin/sleep 0.02\n",
            }.items():
                (tools / name).write_text(body)
                (tools / name).chmod(0o755)
            for name in ("Serenity.jar", "serenity-perf.jar"):
                (work / name).write_text("not a jar\n")
            (work / "sdl").mkdir()
            (work / "sdl" / "libSDL3.so.0").write_text("")
            (work / "calls").write_text("")
            merged = {
                **os.environ,
                "PATH": f"{tools}:{os.environ['PATH']}",
                "WORK": str(work),
                "LATENCY": _LATENCY,
                "SDL3_LIB_DIR": str(work / "sdl"),
                "WAYLAND_DISPLAY": "wayland-1",
                "DISPLAY": ":0",
                "SDL_PX": "3000x1946",
                "SWING_PX": "3000x1946",
                "BENCH_RUN_PAUSE": "0",
                "BENCH_RUNS": "1",
                "BENCH_QUIT_GRACE": "5",
                "BENCH_JCMD": "/nonexistent/jcmd",
                **environment,
            }
            result = subprocess.run(
                ["bash", str(work / "bench" / "stage-a3.sh"), str(work / "Serenity.jar"), str(work / "serenity-perf.jar"), "a3"],
                capture_output=True,
                text=True,
                env=merged,
                check=False,
            )
            return result, (work / "calls").read_text()

    def _assert_stopped(self, result: subprocess.CompletedProcess[str], message: str) -> None:
        output = result.stdout + result.stderr
        self.assertNotEqual(result.returncode, 0, output)
        self.assertIn("STOPPED", output)
        self.assertIn(message, output)
        self.assertNotIn("Arms side by side", output)

    def test_runs_both_arms_at_one_size_and_compares_them(self) -> None:
        result, _ = self._good_run()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("window: 3000x1946px on every arm", result.stdout)
        self.assertIn("Arms side by side", result.stdout)
        for arm in ("swing skia ", "swing skia-raster", "sdl3 compositor swap=1", "sdl3 compositor swap=0"):
            self.assertIn(arm, result.stdout)
        self.assertIn("Steady typing only", result.stdout)
        for arm in ("swing skia steady", "swing skia-raster steady"):
            self.assertIn(f"sdl3 compositor swap=0 against {arm}", result.stdout)

    def test_types_every_steady_run_the_same_way_and_as_often(self) -> None:
        _, calls = self._good_run()
        typed = [line for line in calls.splitlines() if line.startswith("wtype ")]
        texts = [line.split(" -- ")[1] for line in typed]
        self.assertEqual({line.split(" -- ")[0] for line in typed}, {"wtype -s 1000 -d 100"})
        sdl, swing = [t for t in texts if len(t) == 240], [t for t in texts if len(t) == 241]
        self.assertEqual((len(sdl), len(swing), len(texts)), (6, 6, 12))
        self.assertEqual({text[:240] for text in texts}, {sdl[0]})

    def test_stops_when_a_steady_swing_run_lost_a_key(self) -> None:
        result, calls = self._run(SWING_LOST="1")
        self._assert_stopped(result, "240 of 241")
        self.assertNotIn("xdotool type", calls)

    def test_stops_before_any_key_is_typed_when_the_windows_differ(self) -> None:
        result, calls = self._run(SDL_PX="3000x2000")
        self._assert_stopped(result, "3000x2000px")
        self.assertIn("3000x1946px", result.stdout + result.stderr)
        self.assertNotIn("wtype ", calls)
        self.assertNotIn("xdotool type", calls)

    def test_stops_before_typing_into_a_window_that_is_not_the_benchmark(self) -> None:
        result, calls = self._run(FOCUSED="a terminal")
        self._assert_stopped(result, "a terminal")
        self.assertNotIn("wtype ", calls)

    def test_stops_when_an_sdl3_run_is_not_usable(self) -> None:
        for fault in ("swap_interval=1 keys_lost: 1 typed key(s)", "size_changed: window was", "swap_interval=1 failed: x"):
            with self.subTest(fault=fault):
                result, calls = self._run(SDL_FAULT=fault)
                self._assert_stopped(result, fault)
                self.assertEqual(calls.count("wtype "), 1)

    def test_says_what_is_missing_before_launching_anything(self) -> None:
        result, calls = self._run(SDL3_LIB_DIR="/nonexistent")
        self._assert_stopped(result, "libSDL3.so.0")
        self.assertEqual(calls, "")


if __name__ == "__main__":
    unittest.main()
