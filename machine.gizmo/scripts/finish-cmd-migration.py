#!/usr/bin/env python3
from pathlib import Path
import re

ROOT = Path(r"C:\GIZMOS\llambda.gizmos")


def ensure_cmd(t: str) -> str:
    if re.search(r"import\s+qualified\s+ReadWriteAndType\.CommandProcessor\s+as\s+Cmd\b", t):
        return t
    lines = t.splitlines(keepends=True)
    last = -1
    for i, line in enumerate(lines):
        if line.startswith("import "):
            last = i
    ins = "import qualified ReadWriteAndType.CommandProcessor as Cmd\n"
    if last >= 0:
        lines.insert(last + 1, ins)
        return "".join(lines)
    return ins + t


def apply(path: Path, pairs: list[tuple[str, str]]) -> None:
    t = path.read_text(encoding="utf-8")
    t = ensure_cmd(t)
    for old, new in pairs:
        if old not in t:
            print("MISS", path.name)
            print("--- looked for ---")
            print(old[:200])
            continue
        t = t.replace(old, new)
        print("OK", path.name)
    path.write_text(t, encoding="utf-8", newline="\n")


apply(
    ROOT
    / r"machine.gizmo\gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\lib\OperationsHost\Base.hs",
    [
        (
            """gitInput :: FilePath -> [String] -> String -> IO ()
gitInput root args input = do
  let cp = (proc \"git\" args) {cwd = Just root, std_in = CreatePipe}
  (code, out, err) <- readCreateProcessWithExitCode cp input
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> fail (\"git \" ++ unwords args ++ \" failed in \" ++ root ++ \"\\n\" ++ out ++ err)""",
            """gitInput :: FilePath -> [String] -> String -> IO ()
gitInput root args input = do
  let cp = Cmd.pipeStdin (Cmd.inDirectory root (Cmd.proc \"git\" args))
  (code, out, err) <- Cmd.readCreateProcessWithExitCode cp input
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> fail (\"git \" ++ unwords args ++ \" failed in \" ++ root ++ \"\\n\" ++ out ++ err)""",
        ),
    ],
)

apply(
    ROOT
    / r"machine.gizmo\gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\lib\OperationsHost.hs",
    [
        (
            """          (code, _, _) <-
            readCreateProcessWithExitCode
              ((proc \"git\" [\"merge-base\", \"--is-ancestor\", remote, src]) {cwd = Just root})
              \"\"""",
            """          (code, _, _) <-
            Cmd.captureIn (Just root) \"git\" [\"merge-base\", \"--is-ancestor\", remote, src]""",
        ),
        (
            """tryGitApply :: FilePath -> String -> IO Bool
tryGitApply root patch = do
  let cp =
        (proc \"git\" [\"apply\", \"--ignore-whitespace\", \"--3way\", \"--binary\", \"-\"])
          { cwd = Just root,
            std_in = CreatePipe,
            std_out = CreatePipe,
            std_err = CreatePipe
          }
  (mIn, mOut, mErr, ph) <- createProcess cp
  case (mIn, mOut, mErr) of
    (Just hin, Just hout, Just herr) -> do
      RW.prepareHandle hin
      RW.hPutStrText hin patch
      RW.hClose hin
      -- Drain both pipes before waiting, or a chatty git fills one and blocks.
      out <- RW.hGetContentsStrict hout
      err <- RW.hGetContentsStrict herr
      code <- waitForProcess ph
      pure (code == ExitSuccess)
    _ -> do
      code <- waitForProcess ph
      pure (code == ExitSuccess)""",
            """tryGitApply :: FilePath -> String -> IO Bool
tryGitApply root patch = do
  let cp = Cmd.pipeAll (Cmd.inDirectory root (Cmd.proc \"git\" [\"apply\", \"--ignore-whitespace\", \"--3way\", \"--binary\", \"-\"]))
  (mIn, mOut, mErr, ph) <- Cmd.createProcess cp
  case (mIn, mOut, mErr) of
    (Just hin, Just hout, Just herr) -> do
      RW.prepareHandle hin
      RW.hPutStrText hin patch
      RW.hClose hin
      out <- RW.hGetContentsStrict hout
      err <- RW.hGetContentsStrict herr
      code <- Cmd.waitForProcess ph
      pure (code == ExitSuccess)
    _ -> do
      code <- Cmd.waitForProcess ph
      pure (code == ExitSuccess)""",
        ),
        (
            """  (code, _, _) <-
    readCreateProcessWithExitCode
      ((proc \"git\" [\"remote\", \"get-url\", \"origin\"]) {cwd = Just root})
      \"\"""",
            """  (code, _, _) <-
    Cmd.captureIn (Just root) \"git\" [\"remote\", \"get-url\", \"origin\"]""",
        ),
    ],
)

apply(
    ROOT / r"machine.gizmo\self.wires\projects\self\gofur\src\gofur\lib\Gofur\Install.hs",
    [
        (
            """runCapturedProcess :: FilePath -> [String] -> Maybe FilePath -> IO ExitCode
runCapturedProcess program args mcwd = do
  let prettyCabal = \"cabal-exec\" `elem` args
      spec =
        (proc program args)
          { cwd = mcwd,
            std_out = if prettyCabal then Inherit else CreatePipe,
            std_err = if prettyCabal then Inherit else CreatePipe
          }
  if prettyCabal
    then do
      (_, _, _, processHandle) <- createProcess spec
      waitForProcess processHandle
    else do
      (code, _, _) <- readCreateProcessWithExitCode (proc program args) {cwd = mcwd} \"\"
      pure code""",
            """runCapturedProcess :: FilePath -> [String] -> Maybe FilePath -> IO ExitCode
runCapturedProcess program args mcwd = do
  let prettyCabal = \"cabal-exec\" `elem` args
      base = Cmd.withCwd mcwd (Cmd.proc program args)
      spec = if prettyCabal then Cmd.inheritOutput base else Cmd.pipeOutput base
  if prettyCabal
    then do
      (_, _, _, processHandle) <- Cmd.createProcess spec
      Cmd.waitForProcess processHandle
    else do
      (code, _, _) <- Cmd.readCreateProcessWithExitCode (Cmd.withCwd mcwd (Cmd.proc program args)) \"\"
      pure code""",
        ),
    ],
)

apply(
    ROOT / r"machine.gizmo\self.wires\projects\self\garrage\src\garrage\lib\Garrage.hs",
    [
        (
            """runCapturedBuild :: FilePath -> [String] -> Maybe FilePath -> IO ExitCode
runCapturedBuild program args mcwd = do
  let spec =
        (proc program args)
          { cwd = mcwd,
            std_out = Inherit,
            std_err = Inherit
          }
  (_, _, _, processHandle) <- createProcess spec
  waitForProcess processHandle

runQuietCabal :: FilePath -> [String] -> IO ExitCode
runQuietCabal projectRoot cabalArgs = do
  let spec =
        (proc \"cabal\" cabalArgs)
          { cwd = Just projectRoot,
            std_out = CreatePipe,
            std_err = CreatePipe
          }
  (mbOut, mbErr, _, processHandle) <- createProcess spec
  case (mbOut, mbErr) of
    (Just out, Just err) -> do
      _ <- RW.hGetContentsStrict out
      _ <- RW.hGetContentsStrict err
      waitForProcess processHandle
    _ -> waitForProcess processHandle""",
            """runCapturedBuild :: FilePath -> [String] -> Maybe FilePath -> IO ExitCode
runCapturedBuild program args mcwd = do
  let spec = Cmd.inheritOutput (Cmd.withCwd mcwd (Cmd.proc program args))
  (_, _, _, processHandle) <- Cmd.createProcess spec
  Cmd.waitForProcess processHandle

runQuietCabal :: FilePath -> [String] -> IO ExitCode
runQuietCabal projectRoot cabalArgs = do
  let spec = Cmd.pipeOutput (Cmd.inDirectory projectRoot (Cmd.proc \"cabal\" cabalArgs))
  (mbOut, mbErr, _, processHandle) <- Cmd.createProcess spec
  case (mbOut, mbErr) of
    (Just out, Just err) -> do
      _ <- RW.hGetContentsStrict out
      _ <- RW.hGetContentsStrict err
      Cmd.waitForProcess processHandle
    _ -> Cmd.waitForProcess processHandle""",
        ),
    ],
)

# Wires Build - three withCreateProcess cabal lines
p = ROOT / r"machine.gizmo\self.wires\projects\self\wires\lib\Wires\Build.hs"
t = ensure_cmd(p.read_text(encoding="utf-8"))
t2 = t.replace(
    'withCreateProcess (proc "cabal" args) { cwd = Just (root </> "projects") } waitForCreatedProcess',
    'Cmd.withCreateProcess (Cmd.inDirectory (root </> "projects") (Cmd.proc "cabal" args)) waitForCreatedProcess',
)
t2 = t2.replace(
    "withCreateProcess (proc codfishExe [htmlDir, destDir]) waitForCreatedProcess",
    "Cmd.withCreateProcess (Cmd.proc codfishExe [htmlDir, destDir]) waitForCreatedProcess",
)
t2 = t2.replace(
    'readCreateProcessWithExitCode (proc "robocopy" args) ""',
    'Cmd.readCreateProcessWithExitCode (Cmd.proc "robocopy" args) ""',
)
# qualify remaining bare process names used
for name in [
    "waitForProcess",
    "createProcess",
    "readCreateProcessWithExitCode",
    "withCreateProcess",
    "proc ",
    "shell ",
]:
    # careful not to double-qualify
    pass
if t2 != t:
    p.write_text(t2, encoding="utf-8", newline="\n")
    print("OK Build.hs")

# CabalEmit
p = ROOT / r"machine.gizmo\self.wires\projects\self\wires\lib\Wires\CabalEmit.hs"
t = ensure_cmd(p.read_text(encoding="utf-8"))
old = """  let processSpec =
        (proc cabalExe cabalArgs)
          { cwd = Just workDir,
            std_out = CreatePipe,
            std_err = CreatePipe
          }
  (exitCode, out, err) <- readCreateProcessWithExitCode processSpec \"\""""
new = """  let processSpec = Cmd.pipeOutput (Cmd.inDirectory workDir (Cmd.proc cabalExe cabalArgs))
  (exitCode, out, err) <- Cmd.readCreateProcessWithExitCode processSpec \"\""""
if old in t:
    t = t.replace(old, new)
    print("OK CabalEmit runCabalTagged")
else:
    print("MISS CabalEmit runCabalTagged")
old2 = """  let spec =
        (proc cabalExe [\"list-bin\", \"exe:\" ++ exeBase, \"--project-file=cabal.project\"])
          {cwd = Just workDir}
  (code, out, _) <- readCreateProcessWithExitCode spec \"\""""
new2 = """  let spec = Cmd.inDirectory workDir (Cmd.proc cabalExe [\"list-bin\", \"exe:\" ++ exeBase, \"--project-file=cabal.project\"])
  (code, out, _) <- Cmd.readCreateProcessWithExitCode spec \"\""""
if old2 in t:
    t = t.replace(old2, new2)
    print("OK CabalEmit list-bin")
else:
    print("MISS CabalEmit list-bin")
p.write_text(t, encoding="utf-8", newline="\n")

# buttons Main
p = ROOT / r"machine.gizmo\self.wires\projects\self\buttons\app\Main.hs"
t = ensure_cmd(p.read_text(encoding="utf-8"))
t2 = t.replace(
    "withCreateProcess (proc absoluteEndpoint args) { cwd = Just (takeDirectory absoluteEndpoint) }",
    "Cmd.withCreateProcess (Cmd.inDirectory (takeDirectory absoluteEndpoint) (Cmd.proc absoluteEndpoint args))",
)
if t2 != t:
    p.write_text(t2, encoding="utf-8", newline="\n")
    print("OK buttons")

# Onepush / Programs
for rel, old, new in [
    (
        r"machine.gizmo\gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime\Onepush.hs",
        "createProcess spec {cwd = Just absWorkdir}",
        "Cmd.createProcess (Cmd.inDirectory absWorkdir spec)",
    ),
    (
        r"machine.gizmo\gizmos-and-gadgets.wires\projects\gizmo-runtime\src\gizmo-runtime\lib\GizmoRuntime\Programs.hs",
        "createProcess (proc exe args) {cwd = Just workdir}",
        "Cmd.createProcess (Cmd.inDirectory workdir (Cmd.proc exe args))",
    ),
]:
    p = ROOT / rel
    t = ensure_cmd(p.read_text(encoding="utf-8"))
    if old in t:
        t = t.replace(old, new)
        p.write_text(t, encoding="utf-8", newline="\n")
        print("OK", p.name)
    else:
        print("MISS", p.name, old)

# Spec.hs ops
p = ROOT / r"machine.gizmo\gizmos-and-gadgets.wires\projects\operations-hs\src\operations-hs\test\Spec.hs"
t = ensure_cmd(p.read_text(encoding="utf-8"))
replacements = [
    (
        """  sink <- RW.openBinaryWriteHandle output
  (_, _, _, ph) <-
    createProcess
      (proc \"git\" [\"cat-file\", \"blob\", ref ++ \":\" ++ toGitPath path])
        { cwd = Just (sbClone sb),
          std_out = UseHandle sink
        }
  code <- waitForProcess ph""",
        """  sink <- RW.openBinaryWriteHandle output
  (_, _, _, ph) <-
    Cmd.createProcess
      (Cmd.useStdoutHandle sink (Cmd.inDirectory (sbClone sb) (Cmd.proc \"git\" [\"cat-file\", \"blob\", ref ++ \":\" ++ toGitPath path])))
  code <- Cmd.waitForProcess ph""",
    ),
    (
        'readCreateProcessWithExitCode ((proc "operations-hs" args) {cwd = Just (sbClone sb)}) ""',
        'Cmd.captureIn (Just (sbClone sb)) "operations-hs" args',
    ),
    (
        'readCreateProcessWithExitCode (proc "git" ["--version"]) ""',
        'Cmd.capture "git" ["--version"]',
    ),
    (
        'readCreateProcessWithExitCode ((proc "git" args) {cwd = Just root}) ""',
        'Cmd.captureIn (Just root) "git" args',
    ),
    (
        'readCreateProcessWithExitCode ((proc "git" ["show", ref ++ ":" ++ toGitPath p]) {cwd = Just (sbClone sb)}) ""',
        'Cmd.captureIn (Just (sbClone sb)) "git" ["show", ref ++ ":" ++ toGitPath p]',
    ),
]
for old, new in replacements:
    # captureIn returns triple - for places that bound (code, out, err) ok
    # for ops that did readCreateProcessWithExitCode and got (code,out,err) same shape
    if old not in t:
        # try without exact - print miss
        if "operations-hs" in old or "cat-file" in old or "git" in old:
            print("MISS Spec fragment", old[:70])
        continue
    t = t.replace(old, new)
    print("OK Spec fragment")
p.write_text(t, encoding="utf-8", newline="\n")

# Local connector / transport
for rel, pairs in [
    (
        r"llambda-site.gizmo\aws-host.wires\projects\aws-host\local-connector\app\LocalConnectorMain.hs",
        [
            (
                "((proc atlasExe args) {cwd = Just (takeDirectory atlasExe)})",
                "(Cmd.inDirectory (takeDirectory atlasExe) (Cmd.proc atlasExe args))",
            ),
        ],
    ),
    (
        r"llambda-site.gizmo\aws-host.wires\projects\aws-host\transport-tcp\app\LocalConnectorMain.hs",
        [
            (
                'readCreateProcessWithExitCode ((proc nemotron ["--chat", message request]) { cwd = Just dir })',
                'Cmd.readCreateProcessWithExitCode (Cmd.inDirectory dir (Cmd.proc nemotron ["--chat", message request]))',
            ),
        ],
    ),
]:
    p = ROOT / rel
    if not p.exists():
        print("NOFILE", rel)
        continue
    t = ensure_cmd(p.read_text(encoding="utf-8"))
    for old, new in pairs:
        if old in t:
            t = t.replace(old, new)
            print("OK", p.name)
        else:
            print("MISS", p.name, old[:60])
    p.write_text(t, encoding="utf-8", newline="\n")

print("done")
