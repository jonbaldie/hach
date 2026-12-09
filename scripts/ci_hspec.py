"""Select hach-test modules for repository-relative Haskell diff paths."""

import re
from pathlib import Path


ROOT = Path(__file__).resolve().parent.parent
RUNNER = "test/Spec.hs"
EXECUTABLE = "app/Main.hs"
MODULE = r"[A-Z][\w']*(?:\.[A-Z][\w']*)*"
MODULE_HEADER = re.compile(rf"^[ \t]*module\s+({MODULE})", re.MULTILINE)
IMPORT = re.compile(r"(?<![\w'])import(?![\w'])")
IMPORT_MODULE = re.compile(
    rf'\s*(?:(?:qualified|safe)\s+|"[^"\n]*"\s*|\{{-#\s*SOURCE\s*#-\}}\s*)*({MODULE})'
)
CPP_DIRECTIVE = re.compile(r"^[ \t]*#[ \t]*(\w+)", re.MULTILINE)
CPP_CONDITIONALS = {"if", "ifdef", "ifndef", "elif", "else", "endif"}
GHC_PREPROCESSOR = re.compile(r"\{-#\s*OPTIONS_GHC\b[^#]*\s-(?:F\b|pgm|D)")
HACH_BINARY = re.compile(r'"(?:exe:)?hach"')
RUNNER_SPECS = re.compile(
    r'\(\s*"([A-Z][\w\']*(?:\.[A-Z][\w\']*)*)"\s*,')


def _imported_modules(source: str) -> set[str]:
    names = set()
    for keyword in IMPORT.finditer(source):
        match = IMPORT_MODULE.match(source, keyword.end())
        if match is None:
            # An unusual import (such as one with a nested comment) still names
            # its module literally. Scan for names without assuming its layout.
            return set(re.findall(rf"\b{MODULE}", source))
        names.add(match[1])
    return names


def haskell_impact(paths: list[str]) -> tuple[list[str], bool]:
    """Return selected spec modules and whether the executable is affected.

    The caller classifies non-Haskell changes and supplies both sides of renames.
    """
    changed = set(paths) - {RUNNER}
    all_specs = RUNNER in paths
    fallback = (["*"], any(p.startswith(("app/", "src/")) for p in changed))
    if not changed:
        return (["*"] if all_specs else [], False)

    modules = {}
    imports = {}
    subprocess_consumers = set()
    runner_source = None
    try:
        for directory in ("src", "app", "test"):
            for file in (ROOT / directory).rglob("*.hs"):
                path = file.relative_to(ROOT).as_posix()
                source = file.read_text(encoding="utf-8")
                directives = set(CPP_DIRECTIVE.findall(source))
                if directives - CPP_CONDITIONALS or GHC_PREPROCESSOR.search(source):
                    return fallback
                imports[path] = _imported_modules(source)
                if path == RUNNER:
                    runner_source = source
                    continue
                name = ".".join(file.relative_to(ROOT / directory).with_suffix("").parts)
                header = MODULE_HEADER.search(source)
                if header is None or header[1] != name or name in modules:
                    return fallback
                if path != EXECUTABLE:
                    modules[name] = path
                if directory == "test" and HACH_BINARY.search(source):
                    subprocess_consumers.add(path)
    except (OSError, UnicodeError):
        return fallback

    if not changed <= imports.keys() or RUNNER not in imports or EXECUTABLE not in imports:
        return fallback

    # Only modules registered in the runner's spec list are selectable;
    # helper modules the runner imports (e.g. a fixture with no spec of
    # its own) would otherwise be rejected as unknown by the runner.
    registered = set(RUNNER_SPECS.findall(runner_source or ""))
    if not registered:
        # An unparseable registry must not silently select no specs.
        return fallback
    spec_names = imports[RUNNER] & modules.keys() & registered
    if any(not modules[name].startswith("test/") for name in spec_names):
        return fallback

    dependencies = {
        path: {modules[name] for name in names & modules.keys()}
        for path, names in imports.items()
    }
    for path in subprocess_consumers:
        dependencies[path].add(EXECUTABLE)

    selected = []
    covered = set()
    targets = {name: modules[name] for name in spec_names}
    targets['exe:hach'] = EXECUTABLE
    for name, path in sorted(targets.items()):
        reachable = set()
        pending = [path]
        while pending:
            dependency = pending.pop()
            if dependency not in reachable:
                reachable.add(dependency)
                pending.extend(dependencies[dependency] - reachable)
        if changed & reachable:
            selected.append(name)
            covered.update(changed & reachable)
    if not changed <= covered:
        return fallback
    specs = [name for name in selected if name != 'exe:hach']
    if (
        "Hach.ComplexitySpec" in spec_names
        and "Hach.ComplexitySpec" not in specs
        and any(p.startswith(("src/", "app/")) for p in changed)
    ):
        specs = sorted(specs + ["Hach.ComplexitySpec"])
    return (["*"] if all_specs else specs, 'exe:hach' in selected)
