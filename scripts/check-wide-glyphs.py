#!/usr/bin/env python3
"""Verify wideGlyphs in src/Hach/TUI/UI.hs matches Unicode East_Asian_Width W/F."""
from pathlib import Path
import re
import sys
import unicodedata

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_UI = ROOT / "src" / "Hach" / "TUI" / "UI.hs"


def strip_line_comments(source: str) -> str:
    cleaned = []
    for line in source.splitlines():
        in_str = False
        escaped = False
        out = []
        i = 0
        while i < len(line):
            ch = line[i]
            if in_str:
                out.append(ch)
                if escaped:
                    escaped = False
                elif ch == "\\":
                    escaped = True
                elif ch == '"':
                    in_str = False
                i += 1
            else:
                if ch == '"':
                    in_str = True
                    out.append(ch)
                    i += 1
                elif ch == "-" and i + 1 < len(line) and line[i + 1] == "-":
                    break
                else:
                    out.append(ch)
                    i += 1
        cleaned.append("".join(out))
    return "\n".join(cleaned)


def parse_wide_glyphs(source: str) -> set[int]:
    m = re.search(r"^wideGlyphs\s*=\s*\[(.*?)\]", source, re.MULTILINE | re.DOTALL)
    if not m:
        raise SystemExit("ERROR: Could not find wideGlyphs = [...] in UI.hs")
    body = strip_line_comments(m.group(1))
    hex_codes = {int(h, 16) for h in re.findall(r"'\\x([0-9A-Fa-f]+)'", body)}
    lit_chars = {ord(c) for c in re.findall(r"'([^\\'])'", body) if ord(c) > 127}
    return hex_codes | lit_chars


def non_ascii_in_code(source: str) -> set[int]:
    code = strip_line_comments(source)
    return {ord(c) for c in code if ord(c) > 127}


def main() -> int:
    target = Path(sys.argv[1]) if len(sys.argv) > 1 else DEFAULT_UI
    source = target.read_text(encoding="utf-8")
    declared = parse_wide_glyphs(source)
    used = non_ascii_in_code(source)

    errors = []
    for cp in sorted(declared):
        ch = chr(cp)
        eaw = unicodedata.east_asian_width(ch)
        if eaw not in ("W", "F"):
            name = unicodedata.name(ch, "?")
            errors.append(
                f"U+{cp:04X} ({ch!r}, {name}) is in wideGlyphs but has East_Asian_Width={eaw} "
                f"(1 column). Remove it from wideGlyphs in {target} (see Issue #435)."
            )

    for cp in sorted(used):
        ch = chr(cp)
        eaw = unicodedata.east_asian_width(ch)
        if eaw in ("W", "F") and cp not in declared:
            name = unicodedata.name(ch, "?")
            errors.append(
                f"U+{cp:04X} ({ch!r}, {name}) has East_Asian_Width={eaw} (2 columns) "
                f"but is missing from wideGlyphs in {target}. Add '\\x{cp:04X}' to wideGlyphs."
            )

    if errors:
        for err in errors:
            print(f"FAIL: {err}", file=sys.stderr)
        return 1

    print(f"PASS: wideGlyphs ({len(declared)} wide glyph(s)) matches Unicode East_Asian_Width in {target}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
