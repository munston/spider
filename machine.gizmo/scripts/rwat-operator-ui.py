#!/usr/bin/env python3
"""Route all operator UI text I/O through ReadWriteAndType. No compile."""
from __future__ import annotations

from pathlib import Path
import re

ROOT = Path(r"C:\GIZMOS\llambda.gizmos")
SKIP_PARTS = ("dist-newstyle", ".forks", "scripts", "ReadWriteAndType.hs")
# Fixture sources that *contain* putStr as sample code content for transfer tests
SKIP_FIXTURES = ("cog" + "\\fixtures", "cog/fixtures")

IMPORT = "import qualified ReadWriteAndType as RW\n"

# Map Prelude/System.IO operator UI to RW
REPLACEMENTS = [
    # stderr variants first (longer patterns)
    (r"(?<![\w.])hPutStrLn\s+stderr\b", "RW.putStrLnErr"),
    (r"(?<![\w.])hPutStr\s+stderr\b", "RW.putStrErr"),
    (r"(?<![\w.])hPutStrLn\s+stdout\b", "RW.putStrLn"),
    (r"(?<![\w.])hPutStr\s+stdout\b", "RW.putStr"),
    # already-qualified RW.hPutStrLnText stderr -> putStrLnErr
    (r"RW\.hPutStrLnText\s+stderr\b", "RW.putStrLnErr"),
    (r"RW\.hPutStrText\s+stderr\b", "RW.putStrErr"),
    (r"RW\.hPutStrLnText\s+stdout\b", "RW.putStrLn"),
    (r"RW\.hPutStrText\s+stdout\b", "RW.putStr"),
    # plain operator UI
    (r"(?<![\w.])putStrLn\b", "RW.putStrLn"),
    (r"(?<![\w.])putStr\b", "RW.putStr"),
    (r"(?<![\w.])getLine\b", "RW.getLine"),
    (r"(?<![\w.])getContents\b", "RW.getContents"),
    (r"(?<![\w.])isEOF\b", "RW.isEOF"),
    # print — only when used as a bare identifier call (not Debug.Trace, not type Print)
    # Match: print x, print (, print $
    (r"(?<![\w.])print\b(?=\s*[\($]|\s+[A-Za-z_\"'])", "RW.print"),
]


def should_skip(path: Path) -> bool:
    s = str(path)
    if any(p in s for p in SKIP_PARTS):
        return True
    if "fixtures" in path.parts and "cog" in path.parts:
        return True
    return False


def ensure_import(text: str) -> str:
    if re.search(r"import\s+qualified\s+ReadWriteAndType\s+as\s+RW\b", text):
        return text
    if re.search(r"import\s+ReadWriteAndType\b", text) and "as RW" not in text:
        # still add qualified for RW. usage
        pass
    lines = text.splitlines(keepends=True)
    last = -1
    for i, line in enumerate(lines):
        if line.startswith("import "):
            last = i
    if last >= 0:
        lines.insert(last + 1, IMPORT)
        return "".join(lines)
    # after module where
    for i, line in enumerate(lines):
        if line.strip() == "where":
            j = i + 1
            while j < len(lines) and lines[j].strip() == "":
                j += 1
            lines.insert(j, IMPORT)
            return "".join(lines)
    return IMPORT + text


def needs_ui(text: str) -> bool:
    return bool(
        re.search(
            r"(?<![\w.])(putStrLn|putStr|getLine|getContents|print|isEOF|hPutStrLn|hPutStr)\b",
            text,
        )
        or "RW.hPutStrLnText stderr" in text
        or "RW.hPutStrText stderr" in text
        or "RW.hPutStrLnText stdout" in text
    )


def migrate(text: str) -> str:
    if not needs_ui(text):
        return text
    out = ensure_import(text)
    for pat, rep in REPLACEMENTS:
        out = re.sub(pat, rep, out)
    # collapse RW.RW.
    out = out.replace("RW.RW.", "RW.")
    return out


def main() -> None:
    changed = 0
    for path in ROOT.rglob("*.hs"):
        if should_skip(path):
            continue
        try:
            src = path.read_text(encoding="utf-8")
        except Exception as e:
            print("READFAIL", path, e)
            continue
        if not needs_ui(src):
            continue
        dst = migrate(src)
        if dst != src:
            path.write_text(dst, encoding="utf-8", newline="\n")
            changed += 1
            print("OK", path.relative_to(ROOT))
    print("CHANGED", changed)


if __name__ == "__main__":
    main()
