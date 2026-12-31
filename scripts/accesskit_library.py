#!/usr/bin/env python3
"""Fails when a built libaccesskit.so is not the library its header describes, or asks more of a system than ours may.

    python3 scripts/accesskit_library.py DIRECTORY --glibc 2.35

DIRECTORY is what ci/accesskit/build-accesskit.sh wrote. Needs cc, nm and objdump.
"""

from __future__ import annotations

import argparse
import re
import subprocess
import sys
from pathlib import Path

# What every glibc system has; anything else could stop the library from loading.
_ALLOWED = re.compile(r"^(?:lib(?:c|m|gcc_s|dl|pthread|rt)\.so\.\d+|ld-linux[\w.-]*\.so\.\d+)$")

Version = tuple[int, ...]


def declared_functions(preprocessed_header: str) -> set[str]:
    return set(re.findall(r"\b(accesskit_\w+)\s*\((?!\s*\*)", preprocessed_header))


def exported_functions(nm: str) -> set[str]:
    return set(re.findall(r"^[0-9a-f]+ T (\w+)$", nm, re.MULTILINE))


def newest_glibc(objdump: str) -> Version:
    versions = re.findall(r"\bGLIBC_(\d+(?:\.\d+)+)\b", objdump)
    return max((_version(v) for v in versions), default=())


def needed_libraries(objdump: str) -> set[str]:
    return set(re.findall(r"^\s*NEEDED\s+(\S+)$", objdump, re.MULTILINE))


def problems(preprocessed_header: str, nm: str, objdump: str, glibc: Version) -> list[str]:
    declared = declared_functions(preprocessed_header)
    needed = newest_glibc(objdump)
    return [
        *([] if declared else ["the header declares no functions"]),
        *(f"not exported: {name}" for name in sorted(declared - exported_functions(nm))),
        *([f"needs glibc {_dotted(needed)}, newer than {_dotted(glibc)}"] if needed > glibc else []),
        *(f"loads {name}" for name in sorted(needed_libraries(objdump)) if not _ALLOWED.match(name)),
    ]


def _version(text: str) -> Version:
    return tuple(int(part) for part in text.split("."))


def _dotted(version: Version) -> str:
    return ".".join(map(str, version))


def _output(*command: str) -> str:
    return subprocess.run(command, check=True, capture_output=True, text=True).stdout


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--glibc", type=_version, required=True, help="the newest glibc version it may need")
    arguments = parser.parse_args()

    library = arguments.directory / "libaccesskit.so"
    header = _output("cc", "-E", "-P", str(arguments.directory / "include" / "accesskit.h"))
    nm = _output("nm", "-D", "--defined-only", str(library))
    objdump = _output("objdump", "-p", str(library))

    print(f"size: {library.stat().st_size / 1e6:.1f} MB")
    print(f"functions declared: {len(declared_functions(header))}, exported: {len(exported_functions(nm))}")
    print(f"newest glibc needed: {_dotted(newest_glibc(objdump))}")
    print(f"loads: {', '.join(sorted(needed_libraries(objdump)))}")
    found = problems(header, nm, objdump, arguments.glibc)
    for problem in found:
        print(f"::error::{library.name}: {problem}")
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main())
