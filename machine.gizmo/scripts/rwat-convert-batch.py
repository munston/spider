#!/usr/bin/env python3
"""Mechanical migration of Prelude readFile/writeFile to ReadWriteAndType."""
from __future__ import annotations

from pathlib import Path
import re
import sys

ROOT = Path(r"C:\GIZMOS\llambda.gizmos\machine.gizmo")
IMPORT_LINE = "import qualified ReadWriteAndType as RW\n"


def ensure_import(text: str) -> str:
    if re.search(r"import\s+qualified\s+ReadWriteAndType\s+as\s+RW\b", text):
        return text
    if re.search(r"import\s+ReadWriteAndType\b", text):
        # Prefer qualified as RW for consistency when we rewrite call sites to RW.*
        text = re.sub(
            r"import\s+qualified\s+ReadWriteAndType\b(?!\s+as)",
            "import qualified ReadWriteAndType as RW",
            text,
        )
        if re.search(r"import\s+ReadWriteAndType\b", text) and not re.search(
            r"import\s+qualified\s+ReadWriteAndType\s+as\s+RW\b", text
        ):
            text = re.sub(
                r"import\s+ReadWriteAndType\b",
                "import qualified ReadWriteAndType as RW",
                text,
                count=1,
            )
        return text
    lines = text.splitlines(keepends=True)
    last_import = -1
    for i, line in enumerate(lines):
        if line.startswith("import ") or line.startswith("import\t"):
            last_import = i
    if last_import >= 0:
        lines.insert(last_import + 1, IMPORT_LINE)
        return "".join(lines)
    for i, line in enumerate(lines):
        if line.strip() == "where":
            j = i + 1
            while j < len(lines) and lines[j].strip() == "":
                j += 1
            lines.insert(j, IMPORT_LINE)
            return "".join(lines)
    return IMPORT_LINE + text


def convert(text: str) -> str:
    text = ensure_import(text)

    # Normalize eddy-style bare ReadWriteAndType.X to RW.X after we force qualified import
    text = re.sub(r"\bReadWriteAndType\.(readFileText|writeFileText|writeFileTextAs|fileTextBody|fileTextPath|fileTextNewline|FileText|Newline)\b", r"RW.\1", text)

    text = re.sub(
        r"readFileStrict\s*::\s*FilePath\s*->\s*IO\s*String\s*\n"
        r"readFileStrict\s+path\s*=\s*do\s*\n"
        r"\s*text\s*<-\s*readFile\s+path\s*\n"
        r"\s*length\s+text\s*`seq`\s*return\s+text",
        "readFileStrict :: FilePath -> IO String\n"
        "readFileStrict path = RW.fileTextBody <$> RW.readFileText path",
        text,
    )
    text = re.sub(
        r"readFileStrict\s+path\s*=\s*do\s*\n"
        r"\s*text\s*<-\s*readFile\s+path\s*\n"
        r"\s*length\s+text\s*`seq`\s*return\s+text",
        "readFileStrict path = RW.fileTextBody <$> RW.readFileText path",
        text,
    )

    # Common strict helpers:
    # readFile' path = do
    #   text <- readFile path
    #   length text `seq` pure text
    text = re.sub(
        r"readFile'\s*::\s*FilePath\s*->\s*IO\s*String\s*\n"
        r"readFile'\s+path\s*=\s*do\s*\n"
        r"\s*\w+\s*<-\s*readFile\s+path\s*\n"
        r"\s*length\s+\w+\s*`seq`\s*(?:return|pure)\s+\w+",
        "readFile' :: FilePath -> IO String\n"
        "readFile' path = RW.fileTextBody <$> RW.readFileText path",
        text,
    )
    text = re.sub(
        r"readFile'\s+path\s*=\s*do\s*\n"
        r"\s*\w+\s*<-\s*readFile\s+path\s*\n"
        r"\s*length\s+\w+\s*`seq`\s*(?:return|pure)\s+\w+",
        "readFile' path = RW.fileTextBody <$> RW.readFileText path",
        text,
    )

    text = re.sub(
        r"\bmapM\s+readFile\b",
        r"mapM (\\p -> RW.fileTextBody <$> RW.readFileText p)",
        text,
    )

    def repl_read_prime(m: re.Match[str]) -> str:
        expr = m.group(1)
        return f"(RW.fileTextBody <$> RW.readFileText {expr})"

    # readFile' X  -> RW body
    text = re.sub(
        r"(?<![\w.])readFile'\s+(\([^)]+\)|[^\s;]+)",
        repl_read_prime,
        text,
    )

    def repl_read(m: re.Match[str]) -> str:
        expr = m.group(1)
        if "RW.readFileText" in expr or "fileTextBody" in expr:
            return m.group(0)
        return f"(RW.fileTextBody <$> RW.readFileText {expr})"

    text = re.sub(
        r"(?<![\w.])readFile(?!Text|Strict|Latin1|')\s+(\([^)]+\)|[^\s;]+)",
        repl_read,
        text,
    )

    text = re.sub(r"(?<![\w.])writeFile(?!Text)\s+", "RW.writeFileTextAs ", text)
    return text


def needs_convert(src: str) -> bool:
    if re.search(r"(?<![\w.])(readFile'|readFile|writeFile)(?!Text|Latin1)", src):
        return True
    if "readFileStrict path = do" in src or "readFile' path = do" in src:
        return True
    if "ReadWriteAndType.writeFileTextAs" in src or "ReadWriteAndType.readFileText" in src:
        return True
    return False


def main(paths: list[str]) -> int:
    changed = 0
    for raw in paths:
        f = Path(raw)
        if not f.is_absolute():
            f = ROOT / raw
        if not f.exists():
            print("MISSING", f)
            continue
        src = f.read_text(encoding="utf-8")
        if not needs_convert(src):
            print("SKIP", f)
            continue
        out = convert(src)
        if out == src:
            print("NOOP", f)
            continue
        f.write_text(out, encoding="utf-8", newline="\n")
        changed += 1
        try:
            rel = f.relative_to(ROOT)
        except ValueError:
            rel = f
        print("OK", rel)
    print("CHANGED", changed)
    return 0


DEFAULT = [
    r"gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime.hs",
    r"gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime\Parser.hs",
    r"gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime\InstallFreshness.hs",
    r"gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\lib\OperationsHost.hs",
    r"gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\lib\OperationsHost\Base.hs",
    r"gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\lib\OperationsHost\Callsign.hs",
    r"gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\lib\OperationsHost\Gearbox.hs",
    r"gizmos-and-gadgets.wires\projects\merlin\src\merlin\lib\Merlin\Scan.hs",
    r"gizmos-and-gadgets.wires\projects\merlin\src\merlin\lib\Merlin\Scan\Guards.hs",
    r"gizmos-and-gadgets.wires\projects\merlin\src\merlin\lib\Merlin\Scan\ForeignRoot.hs",
    r"gizmos-and-gadgets.wires\projects\merlin\src\merlin\lib\Merlin\Scan\Gearbox.hs",
    r"gizmos-and-gadgets.wires\projects\merlin\src\merlin\lib\Merlin\Scan\CommittedRoot.hs",
    r"gizmos-and-gadgets.wires\projects\accelerator\src\accelerator\lib\Accelerator.hs",
    r"gizmos-and-gadgets.wires\projects\accelerator\src\accelerator\lib\Accelerator\Runtime.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot\Versioning.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot\Versioning\Snapshot.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot\DescriptorEdit.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot\Creation.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot\UnifiedDiff\Apply.hs",
    r"elliot.wires\projects\elliot\src\elliot\lib\Elliot\Ship.hs",
    r"self.wires\projects\self\buttons\app\Main.hs",
    r"self.wires\projects\self\gofur\src\gofur\lib\Gofur\Verification.hs",
]

if __name__ == "__main__":
    args = sys.argv[1:] or DEFAULT
    raise SystemExit(main(args))
