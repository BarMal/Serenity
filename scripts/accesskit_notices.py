#!/usr/bin/env python3
"""Writes the third-party notices for the crates linked into libaccesskit.so.

    cargo metadata --locked --format-version 1 --filter-platform TARGET \\
      | python3 scripts/accesskit_notices.py --apache LICENSE-APACHE > THIRD-PARTY-CRATES.txt

Crates used only while compiling (build scripts, macros) are left out: nothing of them is in the library. A crate that
packs no licence file is taken under Apache-2.0 where it offers that choice; otherwise this fails and names the crate.
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

_LICENCE_FILE = re.compile(r"^(?:un)?licen[cs]e|^copying|^copyright|^notice", re.IGNORECASE)


class MissingLicence(Exception):
    pass


def linked_packages(metadata: dict) -> list[dict]:
    packages = {package["id"]: package for package in metadata["packages"]}
    dependencies = {node["id"]: node["deps"] for node in metadata["resolve"]["nodes"]}
    root = metadata["resolve"]["root"]

    def linked_from(package: str) -> set[str]:
        return {
            dependency["pkg"]
            for dependency in dependencies[package]
            if any(kind["kind"] is None for kind in dependency["dep_kinds"])
            and not _is_macro(packages[dependency["pkg"]])
        }

    reached: set[str] = set()
    frontier = linked_from(root)
    while frontier:
        reached |= frontier
        frontier = {found for package in frontier for found in linked_from(package)} - reached
    return sorted((packages[package] for package in reached), key=lambda p: (p["name"], p["version"]))


def notices(metadata: dict, apache_text: str) -> str:
    packages = linked_packages(metadata)
    covered_by: dict[str, list[str]] = {}
    for package in packages:
        for text in _licence_texts(package, apache_text):
            covered_by.setdefault(text.strip(), []).append(_label(package))
    listing = "\n".join(_entry(package) for package in packages)
    texts = "\n\n".join(f"{'=' * 80}\n{', '.join(labels)}\n{'=' * 80}\n\n{text}" for text, labels in covered_by.items())
    return f"libaccesskit.so contains these Rust crates, unmodified:\n\n{listing}\n\n{texts}\n"


def _is_macro(package: dict) -> bool:
    return any("proc-macro" in target["kind"] for target in package["targets"])


def _label(package: dict) -> str:
    return f"{package['name']} {package['version']}"


def _entry(package: dict) -> str:
    credits = [", ".join(package["authors"]), package["repository"]]
    return f"{_label(package)} ({package['license']}) " + "; ".join(filter(None, credits))


def _licence_texts(package: dict, apache_text: str) -> list[str]:
    directory = Path(package["manifest_path"]).parent
    named = {directory / package["license_file"]} if package["license_file"] else set()
    found = {path for path in directory.iterdir() if path.is_file() and _LICENCE_FILE.match(path.name)}
    texts = [path.read_text(encoding="utf-8", errors="replace") for path in sorted(named | found)]
    if texts:
        return texts
    if _offers_apache(package["license"]):
        return [apache_text]
    raise MissingLicence(f"{_label(package)} ({package['license']}) packs no licence file")


def _offers_apache(expression: str | None) -> bool:
    return "Apache-2.0" in re.split(r"\s+OR\s+|\s*/\s*", expression or "")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--apache", type=Path, required=True, help="the Apache-2.0 licence text")
    arguments = parser.parse_args()
    try:
        sys.stdout.write(notices(json.load(sys.stdin), arguments.apache.read_text(encoding="utf-8")))
    except MissingLicence as missing:
        print(f"::error::{missing}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
