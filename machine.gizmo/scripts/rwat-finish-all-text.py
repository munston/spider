#!/usr/bin/env python3
"""Migrate remaining text I/O into ReadWriteAndType call sites. No compile."""
from __future__ import annotations

from pathlib import Path
import re

ROOT = Path(r"C:\GIZMOS\llambda.gizmos")
SKIP = ("dist-newstyle", ".forks", "scripts", "ReadWriteAndType.hs")

IMPORT = "import qualified ReadWriteAndType as RW\n"


def should_skip(p: Path) -> bool:
    s = str(p)
    return any(x in s for x in SKIP)


def ensure_rw(text: str) -> str:
    if re.search(r"import\s+qualified\s+ReadWriteAndType\s+as\s+RW\b", text):
        return text
    if re.search(r"import\s+ReadWriteAndType\b", text):
        return text
    lines = text.splitlines(keepends=True)
    last = -1
    for i, line in enumerate(lines):
        if line.startswith("import "):
            last = i
    if last >= 0:
        lines.insert(last + 1, IMPORT)
        return "".join(lines)
    return IMPORT + text


def remove_local_latin1(text: str) -> str:
    # Remove local readFileLatin1 definitions
    text = re.sub(
        r"\n--[^\n]*\n(?:--[^\n]*\n)*"
        r"readFileLatin1\s*::\s*FilePath\s*->\s*IO\s*String\s*\n"
        r"readFileLatin1\s+path\s*=\s*do\s*\n"
        r"(?:[ \t]+[^\n]*\n)+",
        "\n",
        text,
    )
    text = re.sub(
        r"\nreadFileLatin1\s*::\s*FilePath\s*->\s*IO\s*String\s*\n"
        r"readFileLatin1\s+path\s*=\s*do\s*\n"
        r"(?:[ \t]+[^\n]*\n)+",
        "\n",
        text,
    )
    return text


def remove_utf8_roundtrip_def(text: str) -> str:
    text = re.sub(
        r"\n--[^\n]*\n(?:--[^\n]*\n)*"
        r"utf8Roundtrip\s*::\s*IO\s*TextEncoding\s*\n"
        r"utf8Roundtrip\s*=\s*mkTextEncoding\s+\"UTF-8//ROUNDTRIP\"\s*\n",
        "\n",
        text,
    )
    text = re.sub(
        r"\nutf8Roundtrip\s*::\s*IO\s*TextEncoding\s*\n"
        r"utf8Roundtrip\s*=\s*mkTextEncoding\s+\"UTF-8//ROUNDTRIP\"\s*\n",
        "\n",
        text,
    )
    return text


def migrate_file(path: Path) -> bool:
    text = path.read_text(encoding="utf-8")
    orig = text

    # CogMain and bare readFile/writeFile
    if re.search(r"(?<![\w.])readFile(?!Text|Strict|Latin1|Bytes|FirstLine|Lazy)", text) or re.search(
        r"(?<![\w.])writeFile(?!Text|Replace|Bytes|Lazy)", text
    ):
        text = ensure_rw(text)
        text = re.sub(
            r"(?<![\w.])readFile(?!Text|Strict|Latin1|Bytes|FirstLine|Lazy)\s+",
            "RW.readFileStrict ",
            text,
        )
        text = re.sub(
            r"(?<![\w.])writeFile(?!Text|Replace|Bytes|Lazy)\s+",
            "RW.writeFileTextAs ",
            text,
        )

    # latin1
    if "readFileLatin1" in text or "latin1" in text or "hSetEncoding" in text:
        text = ensure_rw(text)
        text = remove_local_latin1(text)
        text = re.sub(r"(?<![\w.])readFileLatin1\b", "RW.readFileLatin1", text)

    # withFile path ReadMode hGetLine -> readFileFirstLine
    text = re.sub(
        r"withFile\s+([^\s]+)\s+ReadMode\s+hGetLine",
        r"RW.readFileFirstLine \1",
        text,
    )
    text = re.sub(
        r"try\s*\(\s*withFile\s+([^\s]+)\s+ReadMode\s+hGetLine\s*\)",
        r"try (RW.readFileFirstLine \1)",
        text,
    )

    # T.writeFile / T.readFile
    if "T.writeFile" in text or "T.readFile" in text or "Data.Text.IO" in text:
        text = ensure_rw(text)
        text = re.sub(
            r"T\.writeFile\s+(\S+)\s+(\S+)",
            r"RW.writeFileTextAs \1 (T.unpack \2)",
            text,
        )
        # multi-arg already handled simply - fix unpack if already String
        text = re.sub(
            r"import qualified Data\.Text\.IO as T\n",
            "import qualified Data.Text as T\n",
            text,
        )
        # if still has Text.IO only for write, replace import
        if "T.writeFile" not in text and "T.readFile" not in text:
            text = text.replace("import qualified Data.Text.IO as T\n", "import qualified Data.Text as T\n")

    # LBS.writeFile / BL.writeFile / BS.readFile for file content
    if re.search(r"\bLBS\.writeFile\b|\bBL\.writeFile\b|\bBS\.readFile\b|\bBL\.readFile\b|\bLBS\.readFile\b", text):
        text = ensure_rw(text)
        text = re.sub(r"\bLBS\.writeFile\b", "RW.writeFileLazyBytes", text)
        text = re.sub(r"\bBL\.writeFile\b", "RW.writeFileLazyBytes", text)
        text = re.sub(r"\bBS\.readFile\b", "RW.readFileBytes", text)
        text = re.sub(r"\bBL\.readFile\b", "RW.readFileLazyBytes", text)
        text = re.sub(r"\bLBS\.readFile\b", "RW.readFileLazyBytes", text)

    # hPutStr handle (not stderr/stdout necessarily - all go through policy)
    # Be careful with stderr diagnostics - user said ALL textual. Use hPutStrLnText for stderr too.
    if re.search(r"\bhPutStr\b|\bhPutStrLn\b|\bhGetContents\b|\bhSetEncoding\b|\butf8Roundtrip\b", text):
        text = ensure_rw(text)
        text = remove_utf8_roundtrip_def(text)

        # prepareHandle pattern blocks in gitCapture - rewrite function bodies carefully later
        text = text.replace("utf8Roundtrip", "RW.utf8RoundtripEncoding")
        # After rename, RW.RW. if double
        text = text.replace("RW.RW.utf8RoundtripEncoding", "RW.utf8RoundtripEncoding")

        # hSetEncoding h enc >> hSetNewlineMode h noNewlineTranslation -> prepareHandle
        text = re.sub(
            r"hSetEncoding\s+(\w+)\s+enc\s*>>\s*hSetNewlineMode\s+\1\s+noNewlineTranslation",
            r"RW.prepareHandle \1",
            text,
        )
        text = re.sub(
            r"mapM_\s*\(\\h\s*->\s*hSetEncoding\s*h\s*enc\s*>>\s*hSetNewlineMode\s*h\s*noNewlineTranslation\)",
            r"mapM_ RW.prepareHandle",
            text,
        )

        # hGetContents for pipes - use strict prepared
        # out <- hGetContents hout  -> out <- RW.hGetContentsStrict hout
        # But hGetContentsStrict also calls prepareHandle - double prepare ok
        text = re.sub(
            r"(?<![\w.])hGetContents\s+(\w+)",
            r"RW.hGetContentsStrict \1",
            text,
        )

        # hPutStr hin patch -> RW.hPutStrText hin patch
        text = re.sub(
            r"(?<![\w.])hPutStr\s+(\w+)\s+",
            r"RW.hPutStrText \1 ",
            text,
        )
        text = re.sub(
            r"(?<![\w.])hPutStrLn\s+(\w+)\s+",
            r"RW.hPutStrLnText \1 ",
            text,
        )

        # standalone hSetEncoding hin enc after prepare - may leave orphans
        text = re.sub(
            r"\n\s*enc\s*<-\s*RW\.utf8RoundtripEncoding\s*\n\s*RW\.prepareHandle\s+(\w+)\s*\n",
            r"\n      RW.prepareHandle \1\n",
            text,
        )
        text = re.sub(
            r"\n\s*enc\s*<-\s*RW\.utf8RoundtripEncoding\s*\n\s*hSetEncoding\s+(\w+)\s+enc\s*\n\s*hSetNewlineMode\s+\1\s+noNewlineTranslation\s*\n",
            r"\n      RW.prepareHandle \1\n",
            text,
        )

    # withBinaryFile for text content tests
    if "withBinaryFile" in text:
        text = ensure_rw(text)
        # withBinaryFile path ReadMode $ \handle -> do content <- ... 
        # Prefer RW.readFileStrict / writeFileTextAs when simple
        text = re.sub(
            r"withBinaryFile\s+(\w+)\s+WriteMode\s*\(\\handle\s*->\s*hPutStr\s+handle\s+(\w+)\)",
            r"RW.writeFileTextAs \1 \2",
            text,
        )
        text = re.sub(
            r"withBinaryFile\s+(\w+)\s+WriteMode\s*\(\\handle\s*->\s*RW\.hPutStrText\s+handle\s+(\w+)\)",
            r"RW.writeFileTextAs \1 \2",
            text,
        )
        text = re.sub(
            r"withBinaryFile\s+([^ ]+)\s+ReadMode\s*\$\s*\\handle\s*->\s*do\s*\n\s*content\s*<-\s*RW\.hGetContentsStrict\s+handle",
            r"content <- RW.readFileStrict \1",
            text,
        )

    # Bytes.hPutStr for aeson - writeFileLazyBytes
    if "Bytes.hPutStr" in text or "Aeson.encode" in text and "hPutStr" in text:
        text = ensure_rw(text)
        # leave complex; handle manually if needed

    if text != orig:
        path.write_text(text, encoding="utf-8", newline="\n")
        return True
    return False


def main() -> None:
    changed = 0
    for p in ROOT.rglob("*.hs"):
        if should_skip(p):
            continue
        try:
            if migrate_file(p):
                print("OK", p.relative_to(ROOT))
                changed += 1
        except Exception as e:
            print("ERR", p, e)
    print("CHANGED", changed)


if __name__ == "__main__":
    main()
