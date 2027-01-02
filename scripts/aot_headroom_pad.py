#!/usr/bin/env python3
"""Writes the Java source of the headroom pad scripts/check-aot-trains.sh links ahead of the app (#3321):

    python3 scripts/aot_headroom_pad.py COUNT path/to/SerenityAotHeadroomPad.java

The pad links COUNT lambdas, each capturing a different list of types so that no two share a signature, then runs
the app's Main with the arguments it was given. A cache that still trains with the pad linked has room for about that
many more lambdas in start-up before the JDK's MethodType intern table outgrows what it can archive.
"""

from __future__ import annotations

import itertools
import sys
from pathlib import Path

CLASS_NAME = "SerenityAotHeadroomPad"

_TYPES = (
    "int", "long", "double", "String", "Integer", "Long", "Boolean", "java.util.List", "java.util.Map",
    "java.util.Optional", "StringBuilder", "Character", "Short", "Byte", "Float", "Double",
)
_MOST_CAPTURED = 3
MAX_LAMBDAS = sum(len(_TYPES) ** width for width in range(1, _MOST_CAPTURED + 1))
# javac refuses a method of 64 KB or more of bytecode, which a few hundred of these lambdas would pass.
_LAMBDAS_PER_METHOD = 150

_ZERO = """\
  private static Object zero(String type) {
    switch (type) {
      case "int": case "Integer": return 0;
      case "long": case "Long": return 0L;
      case "double": case "Double": return 0.0;
      case "Float": return 0f;
      case "Short": return (short) 0;
      case "Byte": return (byte) 0;
      case "Character": return 'a';
      case "Boolean": return false;
      case "String": return "";
      case "StringBuilder": return new StringBuilder();
      case "java.util.List": return java.util.List.of();
      case "java.util.Map": return java.util.Map.of();
      default: return java.util.Optional.empty();
    }
  }"""


def _signatures(count: int) -> list[tuple[str, ...]]:
    every = itertools.chain.from_iterable(
        itertools.product(_TYPES, repeat=width) for width in range(1, _MOST_CAPTURED + 1)
    )
    return list(itertools.islice(every, count))


def _lambda(index: int, captured: tuple[str, ...]) -> str:
    declarations = "".join(
        f'{kind} c{index}_{slot} = ({kind}) zero("{kind}"); ' for slot, kind in enumerate(captured)
    )
    names = ", ".join(f"c{index}_{slot}" for slot in range(len(captured)))
    return f"    {{ {declarations}keep[{index}] = (Function<Object, Object>) x -> java.util.Objects.hash({names}); }}"


def source(count: int) -> str:
    if not 0 < count <= MAX_LAMBDAS:
        raise ValueError(f"the pad can hold 1 to {MAX_LAMBDAS} lambdas, not {count}")
    signatures = _signatures(count)
    parts = [
        signatures[start : start + _LAMBDAS_PER_METHOD] for start in range(0, count, _LAMBDAS_PER_METHOD)
    ]
    lines = [
        "import java.util.function.Function;",
        "",
        f"public final class {CLASS_NAME} {{",
        f"  private static final Object[] keep = new Object[{count}];",
    ]
    for number, part in enumerate(parts):
        first = number * _LAMBDAS_PER_METHOD
        lines.append(f"  private static void link{number}() {{")
        lines.extend(_lambda(first + offset, captured) for offset, captured in enumerate(part))
        lines.append("  }")
    lines.append("  public static void main(String[] args) throws Throwable {")
    lines.extend(f"    link{number}();" for number in range(len(parts)))
    lines.append('    Class.forName("Main").getMethod("main", String[].class).invoke(null, (Object) args);')
    lines.append("  }")
    lines.append(_ZERO)
    lines.append("}")
    return "\n".join(lines) + "\n"


def main(argv: list[str]) -> int:
    if len(argv) != 3 or not argv[1].isdigit():
        print(f"usage: {argv[0]} COUNT path/to/{CLASS_NAME}.java", file=sys.stderr)
        return 2
    try:
        text = source(int(argv[1]))
    except ValueError as error:
        print(error, file=sys.stderr)
        return 2
    Path(argv[2]).write_text(text)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
