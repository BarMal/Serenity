#!/usr/bin/env python3
"""Tests for scripts/smoke-test-tui.sh against a stand-in for the terminal interface, and for the steps that run it:

    python3 -m unittest scripts.test_smoke_test_tui -v
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_SCRIPT = _ROOT / "scripts" / "smoke-test-tui.sh"
_STEP = "- name: Smoke-test Linux terminal interface in a bare container"

# Draws, takes the script's keys and saves as the app does. Each flag names one way for it to go wrong.
_APP = """\
#!/usr/bin/env python3
import os, sys, tty
fault = {fault!r}
document = sys.argv[-1]
def show(text):
    sys.stdout.write(text)
    sys.stdout.flush()
if fault == "never starts":
    sys.exit(3)
tty.setraw(0)
text = open(document).read()
show("\\x1b[?1049h" + text)
typed = ""
while True:
    key = os.read(0, 1).decode()
    if key == "\\x10":
        if fault == "palette ends it":
            show("\\x1b[?1049l")
            sys.exit(0)
        show("Commands")
    elif key == "\\x13" and fault != "never saves":
        open(document, "w").write(typed + text)
    elif key == "\\x11":
        break
    elif key.isprintable():
        typed += key
if fault != "leaves the terminal":
    show("\\x1b[?1049l")
sys.exit(4 if fault == "exits with an error" else 0)
"""


def _run(fault: str = "", libraries: str = "libz.so.1 => /lib/libz.so.1") -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory() as directory:
        launcher = Path(directory) / "Serenity"
        launcher.write_text(_APP.format(fault=fault))
        # The machine running these tests may well have a display, so what it has installed is stood in for too.
        ldconfig = Path(directory) / "ldconfig"
        ldconfig.write_text(f"#!/usr/bin/env bash\necho '{libraries}'\n")
        for file in (launcher, ldconfig):
            file.chmod(0o755)
        environment = {**os.environ, "PATH": f"{directory}:{os.environ['PATH']}"}
        return subprocess.run(
            ["bash", str(_SCRIPT), str(launcher), "5"], capture_output=True, text=True, check=False, env=environment
        )


class SmokeTestTuiTest(unittest.TestCase):
    def _assert_fails(self, result: subprocess.CompletedProcess[str], message: str) -> None:
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn(message, result.stderr)

    def test_passes_an_app_that_edits_opens_the_palette_saves_and_quits(self) -> None:
        result = _run()
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_refuses_a_machine_that_has_display_libraries(self) -> None:
        self._assert_fails(_run(libraries="libX11.so.6 => /lib/libX11.so.6"), "would prove nothing here")

    def test_fails_when_the_app_does_not_start(self) -> None:
        self._assert_fails(_run("never starts"), "exited before switching to the alternate screen")

    def test_fails_when_the_palette_ends_the_app(self) -> None:
        self._assert_fails(_run("palette ends it"), "exited before opening the command palette")

    def test_fails_when_the_edit_is_not_saved(self) -> None:
        self._assert_fails(_run("never saves"), "on saving the edit")

    def test_fails_when_the_app_exits_with_an_error(self) -> None:
        self._assert_fails(_run("exits with an error"), "exited with status 4")

    def test_fails_when_the_terminal_is_not_restored(self) -> None:
        self._assert_fails(_run("leaves the terminal"), "without restoring the terminal")


class WorkflowTest(unittest.TestCase):
    def test_both_packaging_workflows_run_it_in_a_container_on_the_packaged_app(self) -> None:
        for name in ("desktop-publish.yml", "desktop-release.yml"):
            with self.subTest(workflow=name):
                text = (_ROOT / ".github" / "workflows" / name).read_text()
                self.assertEqual(text.count(_STEP), 1)
                step = text.split(_STEP)[1].split("      - name: ")[0]
                self.assertIn("if: runner.os == 'Linux'", step)
                self.assertIn('-v "$PWD/dist/Serenity:/app:ro"', step)
                self.assertIn("/scripts/smoke-test-tui.sh /app/bin/Serenity", step)


if __name__ == "__main__":
    unittest.main()
