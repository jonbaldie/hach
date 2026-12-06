#!/usr/bin/env python3
"""Reject bare try/catch/handle on SomeException in src/ and app/ (use Hach.Exception.trySync)."""
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[1]
ALLOW_FILE = Path("src/Hach/Exception.hs")

# Matches bare `try` / `catch` / `handle` paired with `SomeException` on the same
# expression (or `Either SomeException` returned by `try`).
BARE_TRY_RE = re.compile(
    r"\btry\b[^\n]*\bSomeException\b"
    r"|\bSomeException\b[^\n]*\btry\b"
    r"|\b(?:catch|handle)\b[^\n]*\bSomeException\b"
    r"|\bIO\s*\(\s*Either\s+SomeException\b"
)


def strip_comment(line: str) -> str:
    idx = line.find("--")
    return line if idx < 0 else line[:idx]


def scan_file(path: Path, rel: Path) -> list[str]:
    if rel == ALLOW_FILE:
        return []
    hits = []
    lines = path.read_text(encoding="utf-8").splitlines()
    for lineno, raw in enumerate(lines, start=1):
        code = strip_comment(raw)
        if code.lstrip().startswith("import "):
            continue
        if BARE_TRY_RE.search(code):
            hits.append(f"{rel}:{lineno}: {raw.strip()}")
    return hits


def main() -> int:
    roots = [Path(arg) for arg in sys.argv[1:]] if len(sys.argv) > 1 else [ROOT / "src", ROOT / "app"]
    errors = []
    for base in roots:
        if not base.exists():
            continue
        files = [base] if base.is_file() else sorted(base.rglob("*.hs"))
        for fp in files:
            try:
                rel = fp.resolve().relative_to(ROOT)
            except ValueError:
                rel = fp
            errors.extend(scan_file(fp, rel))

    if errors:
        print(
            "FAIL: Found bare SomeException catch/try (swallows AsyncCancelled). "
            "Use `Hach.Exception.trySync` instead:",
            file=sys.stderr,
        )
        for err in errors:
            print(f"  {err}", file=sys.stderr)
        return 1

    print("PASS: No bare SomeException try/catch/handle found in src/ or app/ (all use Hach.Exception.trySync)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
