#!/usr/bin/env python3
"""Tests for scripts/scan_sbom.py, which maps the forked Skiko runtime onto upstream for the dependency scan:

    python3 -m unittest scripts.test_scan_sbom -v
"""

from __future__ import annotations

import io
import json
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from typing import Any

from scripts import scan_sbom

_ROOT = Path(__file__).resolve().parent.parent
_FORK = {
    "type": "library",
    "bom-ref": "pkg:maven/io.github.barmal/skiko-awt-runtime-linux-x64@0.153.0-dngfree.2",
    "group": "io.github.barmal",
    "name": "skiko-awt-runtime-linux-x64",
    "version": "0.153.0-dngfree.2",
    "purl": "pkg:maven/io.github.barmal/skiko-awt-runtime-linux-x64@0.153.0-dngfree.2",
}
_UPSTREAM_API = {
    "type": "library",
    "bom-ref": "pkg:maven/org.jetbrains.skiko/skiko-awt@0.153.0",
    "group": "org.jetbrains.skiko",
    "name": "skiko-awt",
    "version": "0.153.0",
    "purl": "pkg:maven/org.jetbrains.skiko/skiko-awt@0.153.0",
}
_PINS = "# comment\nSKIA_TAG=m153-e63f5d6129\nSKIKO_TAG=v0.153.0\nSKIKO_VERSION=0.153.0\n"


def _bom(*components: dict[str, Any]) -> dict[str, Any]:
    return {"bomFormat": "CycloneDX", "specVersion": "1.6", "components": list(components), "dependencies": []}


class PinsTest(unittest.TestCase):
    def test_reads_keys_and_skips_comments(self) -> None:
        self.assertEqual(
            {"SKIA_TAG": "m153-e63f5d6129", "SKIKO_TAG": "v0.153.0", "SKIKO_VERSION": "0.153.0"},
            scan_sbom.read_pins(_PINS),
        )

    def test_the_committed_pins_name_a_skiko_version(self) -> None:
        pins = scan_sbom.read_pins((_ROOT / "ci" / "skiko" / "pins.env").read_text())
        self.assertRegex(pins["SKIKO_VERSION"], r"^\d+\.\d+\.\d+$")


class UpstreamSkikoTest(unittest.TestCase):
    def test_adds_the_upstream_coordinates_of_each_forked_runtime(self) -> None:
        added = scan_sbom.with_upstream_skiko(_bom(_FORK), "0.153.0")["components"][-1]
        self.assertEqual("org.jetbrains.skiko", added["group"])
        self.assertEqual("skiko-awt-runtime-linux-x64", added["name"])
        self.assertEqual("0.153.0", added["version"])
        self.assertEqual("pkg:maven/org.jetbrains.skiko/skiko-awt-runtime-linux-x64@0.153.0", added["purl"])

    def test_adds_the_upstream_coordinates_of_the_ganesh_and_platform_runtimes_too(self) -> None:
        for family in ("skiko-ganesh-awt-runtime", "skiko-platform-awt-runtime"):
            name = f"{family}-linux-x64"
            fork = {**_FORK, "name": name, "purl": f"pkg:maven/io.github.barmal/{name}@0.158.0-dngfree.1"}
            added = scan_sbom.with_upstream_skiko(_bom(fork), "0.158.0")["components"][-1]
            self.assertEqual(f"pkg:maven/org.jetbrains.skiko/{name}@0.158.0", added["purl"])

    def test_keeps_the_fork_itself(self) -> None:
        components = scan_sbom.with_upstream_skiko(_bom(_FORK), "0.153.0")["components"]
        self.assertIn(_FORK, components)
        self.assertEqual(2, len(components))

    def test_the_added_component_says_what_it_stands_in_for(self) -> None:
        added = scan_sbom.with_upstream_skiko(_bom(_FORK), "0.153.0")["components"][-1]
        self.assertIn({"name": "serenity:upstream-of", "value": _FORK["purl"]}, added["properties"])
        self.assertNotEqual(_FORK["bom-ref"], added["bom-ref"])

    def test_leaves_everything_else_alone(self) -> None:
        self.assertEqual(_bom(_UPSTREAM_API), scan_sbom.with_upstream_skiko(_bom(_UPSTREAM_API), "0.153.0"))

    def test_does_not_change_its_input(self) -> None:
        bom = _bom(_FORK)
        scan_sbom.with_upstream_skiko(bom, "0.153.0")
        self.assertEqual(_bom(_FORK), bom)


class MainTest(unittest.TestCase):
    def test_writes_the_mapped_sbom(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            sbom, pins, out = Path(tmp) / "in.cdx.json", Path(tmp) / "pins.env", Path(tmp) / "scan.cdx.json"
            sbom.write_text(json.dumps(_bom(_FORK)))
            pins.write_text(_PINS)
            self.assertEqual(0, scan_sbom.main([str(sbom), str(pins), str(out)]))
            purls = [component["purl"] for component in json.loads(out.read_text())["components"]]
            self.assertIn("pkg:maven/org.jetbrains.skiko/skiko-awt-runtime-linux-x64@0.153.0", purls)

    def test_fails_without_a_skiko_version_pin(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            sbom, pins, out = Path(tmp) / "in.cdx.json", Path(tmp) / "pins.env", Path(tmp) / "scan.cdx.json"
            sbom.write_text(json.dumps(_bom(_FORK)))
            pins.write_text("SKIA_TAG=m153\n")
            with redirect_stderr(io.StringIO()) as err:
                self.assertEqual(2, scan_sbom.main([str(sbom), str(pins), str(out)]))
            self.assertIn("SKIKO_VERSION", err.getvalue())
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
