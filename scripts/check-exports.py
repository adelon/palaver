"""Report library values without a named importer in the current Cabal build."""

import argparse
from collections import defaultdict
import json
from pathlib import Path
import re
import subprocess
import sys


def interface_exports(compiler, interface):
    result = subprocess.check_output([compiler, "--show-iface", interface], text=True)
    section = re.search(r"(?m)^exports:\n((?:  [^\n]+\n)*)\S", result)
    if not section:
        raise ValueError(f"Unrecognized export section in {interface}")
    for item in section[1].splitlines():
        item = item.strip()
        # Types, constructors, record selectors and operators need a semantic review.
        if re.fullmatch(r"(?:[A-Z][\w']*\.)*[a-z][\w']*", item):
            yield item
        elif not re.fullmatch(r"(?:[A-Z][\w']*\.)*(?:[A-Z][\w']*|\([^\w\s]+\))(?:\{[^{}]*\})?", item):
            raise ValueError(f"Unrecognized export in {interface}: {item}")


def import_lists(dump):
    source = dump.read_text()
    for statement in re.split(r"(?m)^import\s+", source)[1:]:
        normalized = " ".join(statement.split())
        match = re.fullmatch(
            r"(?:qualified )?([A-Z][\w.']*)(?: qualified)?(?: as [\w.']+)?(?: (\(.*\)))?",
            normalized,
        )
        if not match:
            raise ValueError(f"Unrecognized import in {dump}: {normalized}")
        module, names = match.groups()
        yield module, None if names is None else set(re.findall(r"[a-zA-Z_][\w']*", names))
    if source.strip() and not source.startswith("import "):
        raise ValueError(f"Unrecognized minimal-import dump {dump}")


def module_body(path):
    """Source text after the module header and imports, without comments."""
    source = re.sub(r"\{-.*?-\}", " ", path.read_text(), flags=re.S)
    source = re.sub(r"--(?![!#$%&*+./<=>?@\\^|~:]).*", "", source)
    header = re.search(r"(?m)^module\b.*?\bwhere\b", source, flags=re.S)
    if header:
        source = source[header.end():]
    # An import declaration continues on its indented lines.
    return re.sub(r"(?m)^import\b.*(?:\n[ \t]+.*)*", "", source)


class Component:
    def __init__(self, row, compiler_id):
        info = json.loads(Path(row["build-info"]).read_text())
        compiler = info["compiler"]
        if compiler["flavour"] != "ghc" or compiler["compiler-id"] != compiler_id:
            raise ValueError(f"Unexpected build compiler: {compiler}")
        self.name = row["component-name"]
        self.compiler = compiler["path"]
        metadata, = (part for part in info["components"] if part["name"] == self.name)
        self.sources = [Path(metadata["src-dir"]) / directory for directory in metadata["hs-src-dirs"]]
        directory = Path(row["dist-dir"]) / "build"
        self.dumps = {path.stem: path for path in directory.rglob("*.imports")}
        interfaces = {}
        for root in {dump.parent for dump in self.dumps.values()}:
            for interface in root.rglob("*.hi"):
                interfaces[".".join(interface.relative_to(root).with_suffix("").parts)] = interface
        # Cabal's build-info lists library modules, but only the main file of
        # executables and tests. Their other modules are found from Main's imports.
        roots = set(metadata["modules"]) | ({"Main"} if self.name != "lib" else set())
        self.modules = set()
        pending = sorted(roots)
        while pending:
            module = pending.pop()
            if module in self.modules:
                continue
            if module not in self.dumps:
                raise ValueError(f"Missing minimal imports for {module} in {directory}")
            if module not in interfaces:
                raise ValueError(f"Missing interface for {module} in {directory}")
            self.modules.add(module)
            pending.extend(imported for imported, _ in import_lists(self.dumps[module]) if imported in interfaces)
        if not self.modules:
            raise ValueError(f"No modules for {self.name}")
        self.interfaces = {module: interfaces[module] for module in self.modules}
        self.stale = sorted(str(path) for module, path in [*self.dumps.items(), *interfaces.items()]
                            if module not in self.modules)

    def body(self, module):
        relative = Path(*module.split(".")).with_suffix(".hs")
        for directory in self.sources:
            if (directory / relative).is_file():
                return module_body(directory / relative)
        raise ValueError(f"Missing source for {module} in {self.name}")


def audit(builddir):
    plan = json.loads((builddir / "cache/plan.json").read_text())
    rows = [row for row in plan["install-plan"]
            if row.get("style") == "local" and row["pkg-name"] == "palaver"]
    components = [Component(row, plan["compiler-id"]) for row in rows]
    names = {component.name for component in components}
    if "lib" not in names or not all(any(name.startswith(kind) for name in names) for kind in ("exe:", "test:")):
        raise ValueError("Expected a library, executables and tests in the Cabal plan")
    library, = (component for component in components if component.name == "lib")

    owners = set()
    reexporters = defaultdict(set)
    for module in sorted(library.modules - {"Paths_palaver"}):
        for value in interface_exports(library.compiler, library.interfaces[module]):
            origin, _, name = value.rpartition(".")
            if origin:
                reexporters[origin, name].add(module)
            else:
                owners.add((module, name))

    uses = defaultdict(set)
    for component in components:
        for module in component.modules:
            for imported, imported_names in import_lists(component.dumps[module]):
                if imported_names is None:
                    raise ValueError(f"Unexpected open import of {imported} in {component.name}:{module}")
                for name in imported_names:
                    uses[imported, name].add((component.name, module))

    bodies = {}

    def mentions(module, name):
        if module not in bodies:
            bodies[module] = library.body(module)
        return re.search(rf"(?<![\w']){re.escape(name)}(?![\w'])", bodies[module]) is not None

    # A module that imports a value only to re-export it is not a consumer.
    # The importers of the re-exporting module are counted instead.
    candidates = []
    test_only = []
    for module, name in sorted(owners):
        forwarding = reexporters[module, name]
        consumers = {(component, importer)
                     for exporter in {module} | forwarding
                     for component, importer in uses[exporter, name]
                     if not (component == "lib" and importer in forwarding and not mentions(importer, name))}
        if not consumers:
            candidates.append(f"{module}.{name}")
        elif all(component.startswith("test:") for component, _ in consumers):
            test_only.append(f"{module}.{name}")
    stale = [path for component in components for path in component.stale]
    for heading, values in (("No named importer", candidates), ("Used only by tests", test_only),
                            ("Stale build products, ignored", stale)):
        print(f"{heading} ({len(values)})")
        for value in values:
            print(f"  {value}")
    print(f"Read minimal imports for {sum(len(component.modules) for component in components)} modules "
          f"in {len(components)} package components.")
    print("Re-exported values count for the importers of the re-exporting module. That module is itself "
          "a consumer only when its code mentions the name. Types, selectors, operators and instances "
          "require manual review.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("builddir", type=Path)
    try:
        audit(parser.parse_args().builddir)
    except (KeyError, OSError, ValueError, subprocess.CalledProcessError) as error:
        sys.exit(f"Export audit failed: {error}")
