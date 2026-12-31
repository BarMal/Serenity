#!/usr/bin/env python3
"""Checks of the third-party notices written beside libaccesskit.so (scripts/accesskit_notices.py):

    python3 -m unittest scripts.test_accesskit_notices -v
"""

import tempfile
import unittest
from pathlib import Path

from scripts.accesskit_notices import MissingLicence, linked_packages, notices

_NORMAL = [{"kind": None, "target": None}]


def _package(name: str, root: Path, licence: str = "MIT OR Apache-2.0", kind: str = "lib") -> dict:
    directory = root / name
    directory.mkdir(exist_ok=True)
    return {
        "id": name,
        "name": name,
        "version": "1.0.0",
        "license": licence,
        "license_file": None,
        "authors": [f"{name} author"],
        "repository": f"https://example.org/{name}",
        "manifest_path": str(directory / "Cargo.toml"),
        "targets": [{"kind": [kind]}],
    }


def _metadata(packages: list[dict], edges: dict[str, list[tuple[str, list[dict]]]]) -> dict:
    return {
        "packages": packages,
        "resolve": {
            "root": packages[0]["id"],
            "nodes": [
                {"id": p["id"], "deps": [{"pkg": to, "dep_kinds": kinds} for to, kinds in edges.get(p["id"], [])]}
                for p in packages
            ],
        },
    }


class NoticesTests(unittest.TestCase):
    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)

    def test_only_what_ends_up_in_the_library_is_listed(self) -> None:
        packages = [
            _package("root", self.root),
            _package("linked", self.root),
            _package("deeper", self.root),
            _package("macros", self.root, kind="proc-macro"),
            _package("only-macros-use-it", self.root),
            _package("build-tool", self.root),
        ]
        edges = {
            "root": [
                ("linked", _NORMAL),
                ("macros", _NORMAL),
                ("build-tool", [{"kind": "build", "target": None}, {"kind": "dev", "target": None}]),
            ],
            "linked": [("deeper", _NORMAL)],
            "macros": [("only-macros-use-it", _NORMAL)],
        }
        listed = [p["name"] for p in linked_packages(_metadata(packages, edges))]
        self.assertEqual(["deeper", "linked"], listed)

    def test_a_crate_s_own_licence_files_are_given_in_full(self) -> None:
        packages = [_package("root", self.root), _package("linked", self.root, licence="MIT")]
        (self.root / "linked" / "LICENSE-MIT").write_text("Copyright someone\n")
        (self.root / "linked" / "NOTICE").write_text("A notice\n")
        (self.root / "linked" / "README.md").write_text("Not a licence\n")
        text = notices(_metadata(packages, {"root": [("linked", _NORMAL)]}), "APACHE TEXT")
        self.assertIn("linked 1.0.0 (MIT)", text)
        self.assertIn("Copyright someone", text)
        self.assertIn("A notice", text)
        self.assertNotIn("Not a licence", text)

    def test_a_licence_file_the_manifest_names_is_given(self) -> None:
        package = _package("linked", self.root, licence="MIT") | {"license_file": "terms.txt"}
        (self.root / "linked" / "terms.txt").write_text("The terms\n")
        text = notices(_metadata([_package("root", self.root), package], {"root": [("linked", _NORMAL)]}), "APACHE TEXT")
        self.assertIn("The terms", text)

    def test_a_crate_without_a_licence_file_is_taken_under_apache_where_it_offers_that(self) -> None:
        packages = [_package("root", self.root), _package("linked", self.root, licence="MIT/Apache-2.0")]
        text = notices(_metadata(packages, {"root": [("linked", _NORMAL)]}), "APACHE TEXT")
        self.assertIn("linked author", text)
        self.assertEqual(1, text.count("APACHE TEXT"))

    def test_a_crate_whose_terms_cannot_be_given_stops_the_build(self) -> None:
        for licence in ("MIT", "MIT AND Apache-2.0", "(MIT OR Apache-2.0) AND Unicode-3.0", None):
            with self.subTest(licence=licence):
                packages = [_package("root", self.root), _package("linked", self.root, licence=licence)]
                with self.assertRaisesRegex(MissingLicence, "linked 1.0.0"):
                    notices(_metadata(packages, {"root": [("linked", _NORMAL)]}), "APACHE TEXT")


if __name__ == "__main__":
    unittest.main()
