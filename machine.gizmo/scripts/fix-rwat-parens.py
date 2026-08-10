from pathlib import Path

root = Path(r"C:\GIZMOS\llambda.gizmos")

fixes = {
    r"machine.gizmo\self.wires\projects\self\wires\lib\Wires\Build.hs": [
        (
            r"texts <- mapM (\p ->RW.readFileStrict p cabalFiles",
            r"texts <- mapM (\p -> RW.readFileStrict p) cabalFiles",
        ),
    ],
    r"machine.gizmo\gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime.hs": [
        (
            "preserved <- if hadConfig then Just <$> RW.readFileStrict destConfig) else pure Nothing",
            "preserved <- if hadConfig then Just <$> RW.readFileStrict destConfig else pure Nothing",
        ),
        (
            'if exists then RW.readFileStrict path) else pure ""',
            'if exists then RW.readFileStrict path else pure ""',
        ),
    ],
    r"machine.gizmo\gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime\InstallFreshness.hs": [
        (
            "RW.readFileStrict cabal) >>= pure . any (sectionMatches exe) . cabalSections",
            "RW.readFileStrict cabal >>= pure . any (sectionMatches exe) . cabalSections",
        ),
    ],
    r"llambda-site.gizmo\aws-host.wires\projects\aws-host\local-connector\app\ConnectorIdentity.hs": [
        (
            "else trim <$> RW.readFileStrict path) >>= identityFor",
            "else trim <$> RW.readFileStrict path >>= identityFor",
        ),
    ],
}

for rel, pairs in fixes.items():
    p = root / rel
    t = p.read_text(encoding="utf-8")
    for a, b in pairs:
        if a not in t:
            print("MISSING", rel, repr(a[:80]))
        else:
            t = t.replace(a, b)
            print("OK", rel)
    p.write_text(t, encoding="utf-8", newline="\n")

print("--- balance ---")
for f in root.rglob("*.hs"):
    if "dist-newstyle" in str(f) or ".forks" in str(f):
        continue
    for i, line in enumerate(f.read_text(encoding="utf-8").splitlines(), 1):
        if "readFileStrict" not in line:
            continue
        if line.strip().startswith("--"):
            continue
        if line.count("(") != line.count(")"):
            print("BAL", f.relative_to(root), i, line.strip()[:160])
