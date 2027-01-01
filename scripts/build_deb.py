#!/usr/bin/env python3
"""Gives the Linux app image a menu entry, and builds the Debian package from it (#2025).

    python3 scripts/build_deb.py menu-entry dist/Serenity
    python3 scripts/build_deb.py package dist/Serenity --arch amd64 --out dist/Serenity-linux-x64.deb

`menu-entry` puts the desktop entry, the icon and install-menu-entry.sh into the image, for the zip. `package` puts the
image under /opt/serenity, `serenity` on the PATH and the entry in the system's menu.

jpackage's own `--type deb` is not used: it gives the jar a new time, and the JVM then refuses the image's trained start-up
cache, which made a launch take 5.4 s instead of 1.9 s. dpkg-deb keeps each file's time.
"""

from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path
from typing import Callable, Sequence

_ROOT = Path(__file__).resolve().parent.parent
_LINUX = _ROOT / "packaging" / "linux"
_ICON = _ROOT / "src" / "main" / "resources" / "icons" / "serenity.png"
_ENTRY_PATH = Path("share/applications/serenity.desktop")
_ICON_PATH = Path("share/icons/hicolor/256x256/apps/serenity.png")
_MENU_SCRIPT = "install-menu-entry.sh"

_FIRST_VERSION = "1.0.0"
_DESCRIBE = re.compile(r"v(\d+\.\d+\.\d+)(?:-(?!g[0-9a-f]+$)([0-9A-Za-z.]+?))?(?:-(\d+)-g([0-9a-f]+))?")
_SHA = re.compile(r"[0-9a-f]{7,40}")

# The package that holds each system library an image's files name, on every Debian and Ubuntu release alike. The JVM and
# its launcher need the first group; the rest are for the window, so a server that only runs the terminal interface can
# leave them out with --no-install-recommends.
_REQUIRED = {
    "libc.so.6": "libc6",
    "libm.so.6": "libc6",
    "libdl.so.2": "libc6",
    "libpthread.so.0": "libc6",
    "librt.so.1": "libc6",
    "ld-linux-x86-64.so.2": "libc6",
    "ld-linux-aarch64.so.1": "libc6",
    "libstdc++.so.6": "libstdc++6",
    "libgcc_s.so.1": "libgcc-s1",
    "libz.so.1": "zlib1g",
}
_WINDOW = {
    "libX11.so.6": "libx11-6",
    "libXext.so.6": "libxext6",
    "libXrender.so.1": "libxrender1",
    "libXtst.so.6": "libxtst6",
    "libXi.so.6": "libxi6",
    "libGL.so.1": "libgl1",
    "libEGL.so.1": "libegl1",
    "libfontconfig.so.1": "libfontconfig1",
    "libfreetype.so.6": "libfreetype6",
    "libharfbuzz.so.0": "libharfbuzz0b",
}
# Java's sound, smart card, splash screen and image codec libraries, which Serenity does not load.
_UNUSED = {
    "libasound.so.2",
    "libpcsclite.so.1",
    "libgif.so.7",
    "libjpeg.so.8",
    "libjpeg.so.62",
    "liblcms2.so.2",
    "libpng16.so.16",
}
_CLIPBOARD_TOOLS = ["wl-clipboard", "xclip"]


@dataclass(frozen=True)
class Needs:
    depends: list[str]
    recommends: list[str]


def deb_version(describe: str, built: str) -> str:
    """A version dpkg orders by age, from `git describe --tags --long --match 'v[0-9]*' --always` and a build stamp.

    A `~` sorts before the version it follows and a `+` after it, so a pre-release and the nightlies before 1.0.0 come
    before it, and the nightlies made after a release come after that release and before the next.
    """
    found = _DESCRIBE.fullmatch(describe)
    if found:
        number, pre, distance, sha = found.groups()
        base = f"{number}~{pre}" if pre else number
        return base if int(distance or 0) == 0 else f"{base}+nightly.{built}.g{sha}"
    if _SHA.fullmatch(describe):
        return f"{_FIRST_VERSION}~nightly.{built}.g{describe}"
    raise ValueError(f"cannot read a version from git describe output '{describe}'")


def dependencies(libraries: set[str], glibc: str) -> Needs:
    unknown = sorted(libraries - _REQUIRED.keys() - _WINDOW.keys() - _UNUSED)
    if unknown:
        raise ValueError(f"the image needs {', '.join(unknown)}: name the package it is in in scripts/build_deb.py")
    required = sorted({_REQUIRED[name] for name in libraries & _REQUIRED.keys()})
    window = sorted({_WINDOW[name] for name in libraries & _WINDOW.keys()})
    return Needs(
        [f"{package} (>= {glibc})" if package == "libc6" else package for package in required],
        window + _CLIPBOARD_TOOLS,
    )


def _is_elf(path: Path) -> bool:
    with path.open("rb") as file:
        return file.read(4) == b"\x7fELF"


def _is_beside(library: Path, needed: str) -> bool:
    """Whether `needed` names a file by its place from `library`, as Skiko's libraries name each other, and it is there."""
    return needed.startswith("$ORIGIN/") and (library.parent / needed.removeprefix("$ORIGIN/")).is_file()


def image_needs(image: Path) -> Needs:
    files = [path for path in image.rglob("*") if path.is_file() and not path.is_symlink()]
    own = {path.name for path in files}
    libraries: set[str] = set()
    versions = {(2, 17)}
    for path in filter(_is_elf, files):
        dynamic = _output("readelf", "-d", path)
        needed = re.findall(r"\(NEEDED\).*\[(.+)\]", dynamic)
        libraries |= {name for name in needed if not _is_beside(path, name)}
        versions |= {
            tuple(map(int, found.split("."))) for found in re.findall(r"\bGLIBC_(\d+\.\d+)", _output("readelf", "-V", path))
        }
    return dependencies(libraries - own, ".".join(map(str, max(versions))))


def _output(*command: object) -> str:
    return subprocess.run(list(map(str, command)), check=True, capture_output=True, text=True).stdout


def add_menu_entry(image: Path) -> None:
    for source, target in ((_LINUX / "serenity.desktop", _ENTRY_PATH), (_ICON, _ICON_PATH)):
        _install(source, image / target, 0o644)
    _install(_LINUX / _MENU_SCRIPT, image / _MENU_SCRIPT, 0o755)


def _install(source: Path, target: Path, mode: int) -> None:
    target.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(source, target)
    target.chmod(mode)


def _control(version: str, arch: str, needs: Needs, installed_kib: int) -> str:
    return f"""Package: serenity
Version: {version}
Architecture: {arch}
Maintainer: BarMal <BarMal@users.noreply.github.com>
Installed-Size: {installed_kib}
Depends: {", ".join(needs.depends)}
Recommends: {", ".join(needs.recommends)}
Section: editors
Priority: optional
Homepage: https://github.com/BarMal/Serenity
Description: calm text editor for writers and for code
 Serenity opens plain text, Markdown, Word, OpenDocument and rich text files,
 edits in a window or in a terminal, and can export a manuscript as DOCX or
 EPUB. It carries its own Java runtime.
"""


_COPYRIGHT = """Serenity
Source: https://github.com/BarMal/Serenity

Serenity is free software: you can redistribute it and/or modify it under the
terms of the GNU General Public License as published by the Free Software
Foundation, either version 3 of the License, or (at your option) any later
version. The licence is in /opt/serenity/lib/app/LICENSE and, on Debian systems,
in /usr/share/common-licenses/GPL-3.

The software and fonts it carries have licences of their own, listed in
/opt/serenity/lib/app/THIRD-PARTY-NOTICES.md. The licences of the bundled Java
runtime are in /opt/serenity/lib/runtime/legal.
"""


def build(image: Path, version: str, arch: str, out: Path) -> None:
    """Hard links the image into place where it can, since the start-up cache alone is 150 MB."""
    needs = image_needs(image)
    with tempfile.TemporaryDirectory(dir=out.resolve().parent) as tmp:
        root = Path(tmp) / "root"
        root.mkdir(mode=0o755)
        home = root / "opt" / "serenity"
        shutil.copytree(image, home, symlinks=True, copy_function=_link, ignore=_zip_only(image))
        _install(_LINUX / "serenity.desktop", root / "usr" / _ENTRY_PATH, 0o644)
        _install(_ICON, root / "usr" / _ICON_PATH, 0o644)
        (root / "usr/bin").mkdir(parents=True)
        (root / "usr/bin/serenity").symlink_to("/opt/serenity/bin/Serenity")
        notice = root / "usr/share/doc/serenity/copyright"
        notice.parent.mkdir(parents=True)
        notice.write_text(_COPYRIGHT, encoding="utf-8")
        size = sum(path.lstat().st_size for path in root.rglob("*") if not path.is_dir())
        control = root / "DEBIAN" / "control"
        control.parent.mkdir(mode=0o755)
        control.write_text(_control(version, arch, needs, size // 1024), encoding="utf-8")
        # xz, which every supported Debian and Ubuntu reads. SOURCE_DATE_EPOCH would move the jar's time.
        env = {name: value for name, value in os.environ.items() if name != "SOURCE_DATE_EPOCH"}
        subprocess.run(["dpkg-deb", "--root-owner-group", "-Zxz", "-z6", "--build", root, out], check=True, env=env)


def _zip_only(image: Path) -> Callable[[str, list[str]], set[str]]:
    return lambda folder, _: {"share", _MENU_SCRIPT} if Path(folder) == image else set()


def _link(source: str, target: str) -> None:
    try:
        os.link(source, target)
    except OSError:
        shutil.copy2(source, target)


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    entry = commands.add_parser("menu-entry", help="add the menu entry and its script to an app image")
    entry.add_argument("image", type=Path)
    package = commands.add_parser("package", help="build a .deb from an app image")
    package.add_argument("image", type=Path)
    package.add_argument("--arch", required=True, help="Debian's name for it: amd64 or arm64")
    package.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    if args.command == "menu-entry":
        add_menu_entry(args.image)
        return 0
    git = ("git", "-C", _ROOT)
    describe = _output(*git, "describe", "--tags", "--long", "--match", "v[0-9]*", "--always").strip()
    committed = datetime.fromtimestamp(int(_output(*git, "log", "-1", "--format=%ct")), timezone.utc)
    try:
        build(args.image, deb_version(describe, committed.strftime("%Y%m%d%H%M")), args.arch, args.out)
    except ValueError as problem:
        print(f"build_deb: {problem}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
