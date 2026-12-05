#!/usr/bin/env python3
"""Reject POSIX opens that can follow a symlink.

Private files, session directories, and workspace creates all go through
openFd. A flag set without O_NOFOLLOW follows a symlink planted at the
path (#310, #323, and the session-directory pinning that followed). Every
defaultFileFlags update in src/ must set nofollow = True.
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
UPDATE = re.compile(r"defaultFileFlags\s*\{([^}]*)\}")
BARE = re.compile(r"defaultFileFlags(?!\s*\{)")


def mask_noncode(source: str) -> str:
    out = []
    i = 0
    n = len(source)
    while i < n:
        if source.startswith("--", i):
            while i < n and source[i] != "\n":
                out.append(" ")
                i += 1
        elif source.startswith("{-", i):
            depth = 1
            out.extend("  ")
            i += 2
            while i < n and depth:
                if source.startswith("{-", i):
                    depth += 1
                    out.extend("  ")
                    i += 2
                elif source.startswith("-}", i):
                    depth -= 1
                    out.extend("  ")
                    i += 2
                else:
                    out.append("\n" if source[i] == "\n" else " ")
                    i += 1
        elif source[i] == '"':
            out.append(" ")
            i += 1
            while i < n:
                if source[i] == "\\" and i + 1 < n:
                    out.append(" ")
                    out.append("\n" if source[i + 1] == "\n" else " ")
                    i += 2
                    continue
                if source[i] == '"':
                    out.append(" ")
                    i += 1
                    break
                out.append("\n" if source[i] == "\n" else " ")
                i += 1
        else:
            out.append(source[i])
            i += 1
    return "".join(out)


def drop_imports(source: str) -> str:
    lines = source.splitlines(keepends=True)
    out = []
    i = 0
    while i < len(lines):
        if lines[i].startswith("import ") or lines[i].startswith("import\t"):
            block = [lines[i]]
            i += 1
            while i < len(lines) and (lines[i].startswith((" ", "\t")) or lines[i].strip() == ""):
                block.append(lines[i])
                i += 1
            out.append(re.sub(r"[^\n]", " ", "".join(block)))
            continue
        out.append(lines[i])
        i += 1
    return "".join(out)


def violations(path: str, source: str) -> list[str]:
    visible = drop_imports(mask_noncode(source))
    found = []
    for match in UPDATE.finditer(visible):
        if "nofollow = True" not in match.group(1):
            line = visible.count("\n", 0, match.start()) + 1
            found.append(
                f"{path}:{line}: set nofollow = True on this openFd flag set so the "
                "open does not follow a symlink (#310, #323)."
            )
    for match in BARE.finditer(visible):
        line = visible.count("\n", 0, match.start()) + 1
        found.append(
            f"{path}:{line}: pass defaultFileFlags {{ nofollow = True, ... }} "
            "instead of the default flag set (#310, #323)."
        )
    return found


def scan(root: Path = ROOT) -> list[str]:
    found = []
    for path in sorted((root / "src").rglob("*.hs")):
        rel = path.relative_to(root).as_posix()
        found.extend(violations(rel, path.read_text(encoding="utf-8")))
    return found


def main() -> None:
    found = scan()
    if found:
        sys.exit("::error::" + "\n".join(found))
    print("Every POSIX open in src/ sets nofollow.")


if __name__ == "__main__":
    main()
