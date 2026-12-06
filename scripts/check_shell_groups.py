#!/usr/bin/env python3
"""Reject workspace shells that are not started in a killed process group.

run_command, --exec, command hooks, and skill ! lines can background
children. Killing only the shell leaves those children running (#220, #325,
#406). Start foreground shells with runWorkspaceCommand (Hach.ShellGroup)
and background tasks with spawnBackgroundProcess (Hach.Tasks). Both set
create_group and kill the group on timeout and SIGTERM.
"""
import re
import sys
from pathlib import Path

ALLOW = {
    "src/Hach/ShellGroup.hs",
    "src/Hach/Tasks.hs",
}
SHELL = re.compile(r"(?<![A-Za-z0-9_'])shell(?![A-Za-z0-9_'])")
ROOT = Path(__file__).resolve().parent.parent


def mask_noncode(source: str) -> str:
    """Replace comments and string literals with spaces, keeping newlines."""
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
            text = "".join(block)
            # A following indented declaration is not an import. Stop once parens balance
            # and the next line is blank only when the import itself is finished.
            if text.count("(") <= text.count(")"):
                out.append(re.sub(r"[^\n]", " ", text))
                continue
            while i < len(lines) and text.count("(") > text.count(")"):
                text += lines[i]
                i += 1
            out.append(re.sub(r"[^\n]", " ", text))
            continue
        out.append(lines[i])
        i += 1
    return "".join(out)


def shell_lines(source: str) -> list[int]:
    visible = drop_imports(mask_noncode(source))
    return [i for i, line in enumerate(visible.splitlines(), 1) if SHELL.search(line)]


def violations(path: str, source: str) -> list[str]:
    lines = shell_lines(source)
    if not lines:
        return []
    if path in ALLOW:
        if "create_group = True" not in source:
            return [
                f"{path}: {path} may call shell only next to create_group = True, "
                "so the process group is killed on timeout and SIGTERM "
                "(#220, #325, #406). Use runWorkspaceCommand or spawnBackgroundProcess."
            ]
        return []
    return [
        f"{path}:{line}: do not call shell here. Use runWorkspaceCommand for a "
        "foreground command or spawnBackgroundProcess for a background task so "
        "the process group is killed on timeout and SIGTERM (#220, #325, #406)."
        for line in lines
    ]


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
    print("Workspace shells stay inside the process-group runners.")


if __name__ == "__main__":
    main()
