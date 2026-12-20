#!/usr/bin/env python3
"""List the Java runtime bundled in each published app image as a CycloneDX SBOM, for the dependency scan (#2417).

    python3 scripts/release_jre.py target/jre.cdx.json --markdown jre.md assets/desktop-latest/Serenity-*.zip

jpackage bundles a jlink runtime whose `release` file records `JAVA_VERSION`. The scan checks the published assets, not
master: packaging always installs the newest JDK 25, so a fresh build is current, while a release keeps the runtime it
was built with. OSV lists OpenJDK advisories under the Bitnami `jre` package, which it compares as SemVer, so the version
is cut to three parts: `25.0.5.1` as-is matched 39 advisories that 25.0.5 does not have (#2417). Each asset is labelled
by its parent directory (the release tag) and file name.
"""

from __future__ import annotations

import argparse
import json
import re
import sys
import zipfile
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Sequence

# Linux `Serenity/lib/runtime/release`, macOS `Serenity.app/Contents/runtime/Contents/Home/release`,
# Windows `Serenity/runtime/release`.
_RUNTIME_RELEASE = re.compile(r"(?:^|/)runtime/(?:Contents/Home/)?release$")
# The Windows runtime writes its release file with CRLF line ends.
_JAVA_VERSION = re.compile(r'^JAVA_VERSION="([^"]+)"\r?$', re.MULTILINE)


@dataclass(frozen=True)
class Asset:
    label: str
    java_version: str


def java_version(release_text: str) -> str:
    match = _JAVA_VERSION.search(release_text)
    if match is None:
        raise ValueError("no JAVA_VERSION in the runtime's release file")
    return match.group(1)


def semver(version: str) -> str:
    parts = version.split(".")
    if not all(part.isdigit() for part in parts):
        raise ValueError(f"JAVA_VERSION {version!r} is not a dotted number")
    return ".".join((parts + ["0", "0"])[:3])


def runtime_version(path: Path) -> str:
    with zipfile.ZipFile(path) as archive:
        entry = next((name for name in archive.namelist() if _RUNTIME_RELEASE.search(name)), None)
        if entry is None:
            raise ValueError("no runtime release file in the app image")
        return java_version(archive.read(entry).decode("utf-8"))


def jre_bom(assets: list[Asset]) -> dict[str, Any]:
    return {
        "bomFormat": "CycloneDX",
        "specVersion": "1.6",
        "version": 1,
        "components": [
            {
                "type": "platform",
                "bom-ref": f"jre:{asset.label}",
                "name": "jre",
                "version": semver(asset.java_version),
                "purl": f"pkg:bitnami/jre@{semver(asset.java_version)}",
                "properties": [
                    {"name": "serenity:asset", "value": asset.label},
                    {"name": "serenity:java-version", "value": asset.java_version},
                ],
            }
            for asset in assets
        ],
        "dependencies": [],
    }


def markdown(assets: list[Asset]) -> str:
    rows = [f"| `{a.label}` | {a.java_version} | {semver(a.java_version)} |" for a in assets]
    return "\n".join(["| App image | Bundled JRE | Scanned as |", "|---|---|---|", *rows]) + "\n"


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path, help="where to write the SBOM of bundled runtimes")
    parser.add_argument("zips", nargs="*", type=Path, help="app-image zips, each in a directory named after its release")
    parser.add_argument("--markdown", type=Path, help="write a table of asset, bundled JRE and scanned version here")
    args = parser.parse_args(argv)
    if not args.zips:
        print("release_jre: no app-image zips given", file=sys.stderr)
        return 2
    assets = []
    for path in args.zips:
        try:
            assets.append(Asset(f"{path.parent.name}/{path.name}", runtime_version(path)))
            semver(assets[-1].java_version)
        except (ValueError, zipfile.BadZipFile, UnicodeDecodeError) as error:
            print(f"release_jre: {path}: {error}", file=sys.stderr)
            return 2
    args.out.write_text(json.dumps(jre_bom(assets), indent=2) + "\n", encoding="utf-8")
    if args.markdown:
        args.markdown.write_text(markdown(assets), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
