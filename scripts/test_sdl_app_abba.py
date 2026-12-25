#!/usr/bin/env python3
"""Tests for bench/sdl-app-abba.sh, the application's SDL3 window against its Swing one, against stand-ins for the JVM,
the typing tools and the compositor:

    python3 -m unittest scripts.test_sdl_app_abba -v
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

_JAVA = """\
#!/usr/bin/env bash
if [[ "$1" == -version ]]; then echo 'openjdk version "25.0.5" 2026-10-20' >&2; exit 0; fi
echo "java $*" >> "$WORK/calls"
window=skia; total=20.00
for arg in "$@"; do case "$arg" in -Duser.home=*) home="${arg#-Duser.home=}";; --window-host=sdl3) window=sdl3; total=15.00;; esac; done
mkdir -p "$home/.local/state/serenity"
log="$home/.local/state/serenity/serenity.log"
{ echo "Initial render completed, starting main loop"
  echo "[FRAME] backend=$window window=5.0s | render p50=2.00 p95=3.00 max=4.00 n=10 ms"
} > "$log"
until [[ -e "$WORK/typed" ]]; do /bin/sleep 0.02; done
for ((i = 0; i < $(cat "$WORK/typed") - ${LOST:-0}; i++)); do
  echo "[LATENCY] seq=$i when_to_edt=0 render=9.00 total=$total ms"
done >> "$log"
rm "$WORK/typed"
exec /bin/sleep 600
"""
_XDOTOOL = """\
#!/usr/bin/env bash
case "$1" in
  search) echo 4194311 ;;
  getwindowname) echo Serenity ;;
  getwindowgeometry) echo "Window 4194311"; echo "  Position: 0,27 (screen: 0)"; echo "  Geometry: 3000x1946" ;;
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
_HYPRCTL = """\
#!/usr/bin/env bash
if [[ "$1" == monitors ]]; then echo '[{"id": 0, "scale": 2.0}]'; exit; fi
echo "{\\"title\\": \\"${FOCUSED:-Serenity}\\", \\"size\\": [1500, ${SDL_HEIGHT:-973}], \\"monitor\\": 0}"
"""


class SdlAppAbbaTest(unittest.TestCase):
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
            (work / "Serenity.jar").write_text("not a jar\n")
            (work / "sdl").mkdir()
            (work / "sdl" / "libSDL3.so.0").write_text("")
            (work / "calls").write_text("")
            merged = {
                **os.environ,
                "PATH": f"{tools}:{os.environ['PATH']}",
                "WORK": str(work),
                "SDL3_LIB_DIR": str(work / "sdl"),
                "WAYLAND_DISPLAY": "wayland-1",
                "DISPLAY": ":0",
                "BENCH_RUN_PAUSE": "0",
                "BENCH_QUIT_GRACE": "5",
                "BENCH_JCMD": "/nonexistent/jcmd",
                **environment,
            }
            result = subprocess.run(
                ["bash", str(work / "bench" / "sdl-app-abba.sh"), str(work / "Serenity.jar"), "app"],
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
        self.assertNotIn("against", result.stdout)

    def test_compares_the_two_windows_at_one_size(self) -> None:
        result, _ = self._good_run()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("window: 3000x1946px on every arm", result.stdout)
        self.assertIn("app in the SDL3 window against swing skia steady: p50 -25.0%, p95 -25.0%", result.stdout)

    def test_launches_each_window_three_times_in_alternating_order(self) -> None:
        _, calls = self._good_run()
        launches = [line for line in calls.splitlines() if line.startswith("java ")]
        order = ["sdl3" if "--window-host=sdl3" in line else "swing" for line in launches]
        # The first launch only measures the Swing window.
        self.assertEqual(order, ["swing", "sdl3", "swing", "swing", "sdl3", "sdl3", "swing"])
        self.assertEqual(calls.count("wtype "), 6)

    def test_stops_before_a_key_is_typed_when_the_windows_differ(self) -> None:
        result, calls = self._run(SDL_HEIGHT="1000")
        self._assert_stopped(result, "size_mismatch: window is 3000x2000px, 3000x1946px was asked for")
        self.assertNotIn("wtype ", calls)

    def test_stops_when_a_key_was_not_painted(self) -> None:
        result, _ = self._run(LOST="1")
        self._assert_stopped(result, "240 of 241")

    def test_says_what_is_missing_before_launching_anything(self) -> None:
        result, calls = self._run(SDL3_LIB_DIR="/nonexistent")
        self._assert_stopped(result, "libSDL3.so.0")
        self.assertEqual(calls, "")


if __name__ == "__main__":
    unittest.main()
