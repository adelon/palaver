#!/usr/bin/env python3
"""Report classes in static/palaver.css that no page can ever carry.

A class counts as used when it appears as a whole word in the Haskell code
that renders HTML (src/, app/) or in the JavaScript served from static/.
Tests are not references: a class that only a test selects is still dead CSS.

One kind of class name is built at runtime: a string literal that ends in a
modifier prefix and is then concatenated, such as
`"interaction-material--" <> blockRole block`. Every class starting with such
a `block--` prefix counts as used.

Exits with status 1 and prints the unused classes if there are any.
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
STYLESHEET = ROOT / "static" / "palaver.css"
NAME_CHARS = "A-Za-z0-9_-"


def stylesheet_classes():
    css = re.sub(r"/\*.*?\*/", "", STYLESHEET.read_text(), flags=re.DOTALL)
    css = re.sub(r"""("[^"]*"|'[^']*')""", "", css)
    preludes = re.findall(r"([^{};]+)\{", css)
    selectors = [p for p in preludes if not p.strip().startswith("@")]
    return {name for s in selectors for name in re.findall(rf"\.(-?[A-Za-z_][{NAME_CHARS}]*)", s)}


def reference_sources():
    files = [*ROOT.joinpath("src").rglob("*.hs"), *ROOT.joinpath("app").rglob("*.hs"),
             *ROOT.joinpath("static").glob("*.js")]
    return "\n".join(path.read_text(encoding="utf-8") for path in files)


def main():
    sources = reference_sources()
    dynamic_prefixes = set(re.findall(rf'([{NAME_CHARS}]+--)"\s*<>', sources))
    unused = sorted(
        name for name in stylesheet_classes()
        if not re.search(rf"(?<![{NAME_CHARS}]){re.escape(name)}(?![{NAME_CHARS}])", sources)
        and not any(name.startswith(prefix) for prefix in dynamic_prefixes))
    for name in unused:
        print(name)
    return 1 if unused else 0


if __name__ == "__main__":
    sys.exit(main())
