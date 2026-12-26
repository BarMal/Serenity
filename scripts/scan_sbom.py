#!/usr/bin/env python3
"""Add the upstream Skiko coordinates of the forked Skiko runtime to a copy of the SBOM, for the dependency scan (#2417).

    python3 scripts/scan_sbom.py target/Serenity.cdx.json ci/skiko/pins.env target/scan.cdx.json

The runtime natives Serenity ships are rebuilt without the DNG SDK and published as `io.github.barmal:skiko-awt-runtime-*`,
`skiko-ganesh-awt-runtime-*` and `skiko-platform-awt-runtime-*` at a version of their own (`0.158.0-dngfree.1`), so an advisory filed against JetBrains' `org.jetbrains.skiko` artifact
would never match them. Each fork gets a companion component under JetBrains' group, at the Skiko version it is built
from (`SKIKO_VERSION` in `ci/skiko/pins.env`, not parsed out of the fork's version string). The fork stays in as well.
The release SBOM is left untouched: the companion is only for scanning.
"""

from __future__ import annotations

import argparse
import copy
import json
import sys
from pathlib import Path
from typing import Any, Sequence

FORK_GROUP = "io.github.barmal"
UPSTREAM_GROUP = "org.jetbrains.skiko"
# Skiko's runtime families since 0.158.0: the core library, and the ganesh and platform libraries that link against it.
RUNTIME_PREFIXES = ("skiko-awt-runtime-", "skiko-ganesh-awt-runtime-", "skiko-platform-awt-runtime-")


def read_pins(text: str) -> dict[str, str]:
    pairs = (line.split("=", 1) for line in text.splitlines() if "=" in line and not line.lstrip().startswith("#"))
    return {key.strip(): value.strip() for key, value in pairs}


def _upstream(fork: dict[str, Any], skiko_version: str) -> dict[str, Any]:
    purl = f"pkg:maven/{UPSTREAM_GROUP}/{fork['name']}@{skiko_version}"
    return {
        "type": "library",
        "bom-ref": f"serenity-scan:{purl}",
        "group": UPSTREAM_GROUP,
        "name": fork["name"],
        "version": skiko_version,
        "purl": purl,
        "properties": [{"name": "serenity:upstream-of", "value": fork.get("purl", "")}],
    }


def with_upstream_skiko(bom: dict[str, Any], skiko_version: str) -> dict[str, Any]:
    mapped = copy.deepcopy(bom)
    forks = [
        component
        for component in bom.get("components", [])
        if component.get("group") == FORK_GROUP and component.get("name", "").startswith(RUNTIME_PREFIXES)
    ]
    mapped["components"] = [*mapped.get("components", []), *(_upstream(fork, skiko_version) for fork in forks)]
    return mapped


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("sbom", type=Path, help="the CycloneDX SBOM `sbt makeBom` wrote")
    parser.add_argument("pins", type=Path, help="ci/skiko/pins.env")
    parser.add_argument("out", type=Path, help="where to write the SBOM to scan")
    args = parser.parse_args(argv)
    skiko_version = read_pins(args.pins.read_text(encoding="utf-8")).get("SKIKO_VERSION")
    if not skiko_version:
        print(f"scan_sbom: {args.pins} sets no SKIKO_VERSION", file=sys.stderr)
        return 2
    bom = json.loads(args.sbom.read_text(encoding="utf-8"))
    args.out.write_text(json.dumps(with_upstream_skiko(bom, skiko_version), indent=2) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
