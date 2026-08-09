module Elliot where

import Control.Exception
import Control.Monad
import Control.Monad.IO.Class
import qualified Elliot.Repl as Repl
import Data.List
import Data.Maybe
import Elliot.Cog
import Elliot.Cog.Tooling
import Elliot.Creation
import Elliot.DescriptorEdit
import Elliot.FileEdit
import Elliot.UnifiedDiff
import Elliot.UnifiedDiff.Apply
import Elliot.Versioning
import Elliot.Bootstrap
import Elliot.Versioning.Manifest
import Elliot.Versioning.Report
import Robocop.ModuleTransfer
import Elliot.Shielding
import Elliot.Ship
import Folders.Routes
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Process

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "cog-descriptor-edits", routeArgs = [], routePrecog = "\\s -> \"cog-descriptor-edits: ok\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--list\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "config", routeArgs = [], routePrecog = "\\s -> \"config\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "check", routeArgs = [], routePrecog = "\\s -> \"check\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "clean", routeArgs = [], routePrecog = "\\s -> \"cleaned\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "install", routeArgs = [], routePrecog = "\\s -> \"installed\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "surface", routeArgs = [], routePrecog = "\\s -> \"surface\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "resolve", routeArgs = ["program"], routePrecog = "\\s -> \"resolve\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "wires", routeArgs = ["args"], routePrecog = "\\s -> \"wires\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "forks", routeArgs = ["repo", "args"], routePrecog = "\\s -> \"forks\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "submit", routeArgs = ["json-file", "repo"], routePrecog = "\\s -> \"submit\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "assist-submit", routeArgs = ["json-file", "repo"], routePrecog = "\\s -> \"assist-submit: ok\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "github-push", routeArgs = ["repo"], routePrecog = "\\s -> \"github-push: ok\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "github-pull", routeArgs = ["repo"], routePrecog = "\\s -> \"github-pull: ok\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "amalgamate", routeArgs = ["repo"], routePrecog = "\\s -> \"amalgamate\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "accept-epoch", routeArgs = ["repo"], routePrecog = "\\s -> \"accept-epoch\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "promote", routeArgs = ["repo"], routePrecog = "\\s -> \"promote\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "create-agent-gizmo", routeArgs = ["gizmo", "engine"], routePrecog = "\\s -> \"create-agent-gizmo\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "delete-gizmo-path", routeArgs = ["path"], routePrecog = "\\s -> \"delete-gizmo-path\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "check-gizmo-isolated", routeArgs = ["ring.gizmo"], routePrecog = "\\s -> \"gizmo not isolated\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "collections", routeArgs = [], routePrecog = "\\s -> \"collection\" `isInfixOf` s" },
    VerifiedRoute
      { routeOption = "module-transfer-plan",
        routeArgs =
          [ "lib/Elliot/HsText.hs",
            "Elliot.ModuleTransfer.Sample",
            "trimBlock"
          ],
        routePrecog =
          "\\s -> \"LS_MODULE_TRANSFER_V1\" `isInfixOf` s && \"symbol: trimBlock\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "read-hs",
        routeArgs = ["lib/Elliot/HsText.hs"],
        routePrecog = "\\s -> \"read-hs:\" `isInfixOf` s && \"trimBlock\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "grep-hs",
        routeArgs = ["trimBlock", "lib"],
        routePrecog = "\\s -> \"grep-hs:\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "read-project",
        routeArgs = ["package.nut"],
        routePrecog = "\\s -> \"read-project:\" `isInfixOf` s && \"depends:\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "grep-project",
        routeArgs = ["depends", "."],
        routePrecog = "\\s -> \"grep-project:\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "hs-diff",
        routeArgs = ["lib/Elliot/HsText.hs", "cog/fixtures/file-edit/proposed.hs"],
        routePrecog = "\\s -> \"LS_HS_FILE_DIFF_V1\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "hs-patch",
        routeArgs = ["lib/Elliot/HsText.hs", "cog/fixtures/file-edit/proposed.hs"],
        routePrecog = "\\s -> \"LS_FORK_JSON_PATCH_V1\" `isInfixOf` s && \"LS_HS_FILE_EDIT_V1\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-module-transfer-line-endings",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-module-transfer-line-endings: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-module-transfer-bindings",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-module-transfer-bindings: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-package-module-creation",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-package-module-creation: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-bootstrap-tiers",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-bootstrap-tiers: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-version-manifest",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-version-manifest: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "shielding-contract",
        routeArgs = [],
        routePrecog =
          "\\s -> \"elliot-shielding-contract: ok\" `isInfixOf` s && \"import-shielding: rejected\" `isInfixOf` s && \"export-shielding: rejected\" `isInfixOf` s && \"open-import: accepted\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "shielding-reject",
        routeArgs = [],
        routePrecog =
          "\\s -> \"elliot-shielding-reject: ok\" `isInfixOf` s && \"import-shielding: ok\" `isInfixOf` s && \"export-shielding: ok\" `isInfixOf` s && \"open-import: ok\" `isInfixOf` s"
      }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "delete-gadget", routeOptoutReason = "destructive structural op; delegated to gizmo-runtime and must be exercised only in an isolated collection fixture" },
    RouteOptout { routeOptoutOption = "rename-gadget", routeOptoutReason = "structural rename op; delegated to gizmo-runtime and must be exercised only in an isolated collection fixture" },
    RouteOptout { routeOptoutOption = "rename-gizmo", routeOptoutReason = "structural rename op; delegated to gizmo-runtime and must be exercised only in an isolated collection fixture" },
    RouteOptout { routeOptoutOption = "rename-package", routeOptoutReason = "structural rename op; delegated to gizmo-runtime and must be exercised only in an isolated collection fixture" },
    RouteOptout { routeOptoutOption = "check-collection-integrity", routeOptoutReason = "collection-wide gate invariant; delegated to gizmo-runtime and exercised through its structural lifecycle" },
    RouteOptout { routeOptoutOption = "merge-gizmo", routeOptoutReason = "structural composition op; delegated to gizmo-runtime and exercised through its lifecycle" },
    RouteOptout { routeOptoutOption = "merge-gadget", routeOptoutReason = "structural composition op; delegated to gizmo-runtime and exercised through its lifecycle" },
    RouteOptout { routeOptoutOption = "split-gadget", routeOptoutReason = "structural composition op; delegated to gizmo-runtime and exercised through its lifecycle" },
    RouteOptout { routeOptoutOption = "detach", routeOptoutReason = "alias of split-gadget; delegated to gizmo-runtime" },
    RouteOptout { routeOptoutOption = "attach", routeOptoutReason = "alias of merge-gizmo; delegated to gizmo-runtime" },
    RouteOptout { routeOptoutOption = "refresh-gizmo-path", routeOptoutReason = "structural composition op; delegated to gizmo-runtime and exercised through its lifecycle" },
    RouteOptout { routeOptoutOption = "onepush", routeOptoutReason = "lifecycle op; runs real gadget install paths and must not be verified with placeholder args" },
    RouteOptout { routeOptoutOption = "uninstall", routeOptoutReason = "lifecycle op; runs real gadget uninstall paths and must not be verified with placeholder args" },
    RouteOptout { routeOptoutOption = "refresh-all", routeOptoutReason = "lifecycle op; rebuilds stale bins via junctioned gate onepush" },
    RouteOptout { routeOptoutOption = "module-transfer-submit", routeOptoutReason = "lands LS_FORK_JSON_PATCH_V1 via forks; requires repo= and agent=" },
    RouteOptout { routeOptoutOption = "hs-submit", routeOptoutReason = "lands LS_FORK_JSON_PATCH_V1 via forks; requires repo= and agent=" },
    RouteOptout { routeOptoutOption = "hs-json-diff-submit", routeOptoutReason = "validates and lands one JSON unified .hs diff via forks; requires repo= and agent=" },
    RouteOptout { routeOptoutOption = "hs-json-diff-apply", routeOptoutReason = "applies one guarded JSON unified .hs diff to an isolated evaluation copy" },
    RouteOptout { routeOptoutOption = "hs-reconcile-submit", routeOptoutReason = "derives governed unified diff from proposed full file and lands via forks; requires repo= and agent=" },
    RouteOptout { routeOptoutOption = "hs-replace-submit", routeOptoutReason = "lands LS_FORK_JSON_PATCH_V1 via forks; requires repo= and agent=" },
    RouteOptout { routeOptoutOption = "codebase-safety-status", routeOptoutReason = "cheap read-only status for gizmos-wide .hs fingerprint stamp" },
    RouteOptout { routeOptoutOption = "codebase-safety-advance", routeOptoutReason = "records fingerprint stamp; also invoked automatically after submit lands edits" },
    RouteOptout { routeOptoutOption = "land", routeOptoutReason = "governed landing; pushes to the origin, promotes, and copies over the live tree, so it must not be exercised with placeholder args" },
    RouteOptout { routeOptoutOption = "crash", routeOptoutReason = "governed lane landing; pushes to the origin and copies over the live tree, so it must not be exercised with placeholder args" },
    RouteOptout { routeOptoutOption = "ship", routeOptoutReason = "lifecycle op; stages the whole collection and cleans every gadget in the copy" },
    RouteOptout { routeOptoutOption = "safety-advance", routeOptoutReason = "records fingerprint stamp then reinstalls; runs real gadget install paths" }
  ]

-- Gate invocations: CLI uses runRuntime (exit on failure); REPL uses runRuntimeCapture.
type Runner = Config -> [String] -> IO String

data CliOverrides = CliOverrides
  { overrideAuthority :: Maybe FilePath,
    overrideTarget :: Maybe String,
    overrideAgent :: Maybe String,
    overrideRepo :: Maybe FilePath
  }
  deriving (Show)

emptyOverrides :: CliOverrides
emptyOverrides = CliOverrides Nothing Nothing Nothing Nothing

data Config = Config
  { cfgFile :: FilePath,
    cfgRepo :: FilePath,
    cfgAuthority :: FilePath,
    cfgConsumer :: String,
    cfgRuntime :: FilePath,
    cfgElliotWires :: FilePath,
    cfgGizmo :: String,
    cfgGadget :: String,
    cfgTarget :: String,
    cfgTargetFromCli :: Bool,
    cfgAgent :: String,
    cfgAgentFromCli :: Bool,
    cfgAgents :: [String],
    cfgVerify :: String,
    cfgApply :: Bool
  }
  deriving (Show)

go :: String -> [String] -> IO String
go "--list" [] = pure (show commands)
go "--list" _ = pure "--list expects no arguments"
go "repl" args = do
  let (configFile, _) = extractConfigFile "elliot.config" args
  runRepl configFile
go option args = dispatchCommand (option : args)

dispatchCommand :: [String] -> IO String
dispatchCommand tokens =
  case parseInvocation tokens of
    Left err -> fail err
    Right (configFile, overrides, "repl", _) -> runRepl configFile >> pure ""
    Right (configFile, overrides, command, rest) -> do
      config <- withOverrides overrides =<< loadConfigForCommand configFile command
      validateInvocation command config
      dispatch config command rest

configFreeCommands :: [String]
configFreeCommands =
  [ "cog-descriptor-edits",
    "module-transfer-list",
    "module-transfer-audit",
    "module-transfer-audit-tree",
    "module-transfer-plan",
    "module-transfer-diff",
    "module-transfer-patch",
    "read-hs",
    "grep-hs",
    "read-project",
    "grep-project",
    "hs-diff",
    "hs-patch",
    "hs-replace",
    "cog-module-transfer-line-endings",
    "cog-module-transfer-bindings",
    "cog-package-module-creation",
    "cog-bootstrap-tiers",
    "cog-version-manifest",
    "package-create-patch",
    "module-create-patch",
    "module-delete-patch",
    "tool-path",
    "run-tool",
    "install-tools",
    "versions",
    "publish-plan",
    "publish-apply",
    "shielding-contract",
    "shielding-reject"
  ]

loadConfigForCommand :: FilePath -> String -> IO Config
loadConfigForCommand requested command = do
  exists <- doesFileExist requested
  if exists
    then loadConfig requested
    else
      if command `elem` configFreeCommands
        then minimalConfig requested
        else fail ("elliot config not found: " ++ requested)

minimalConfig :: FilePath -> IO Config
minimalConfig requested = do
  cwd <- getCurrentDirectory
  let base = takeDirectory (normalise requested)
      repo = if null base || base == "." then cwd else base
  pure
    Config
      { cfgFile = requested,
        cfgRepo = repo,
        cfgAuthority = "elliot.gadgets",
        cfgConsumer = "elliot",
        cfgRuntime = "",
        cfgElliotWires = "",
        cfgGizmo = "sbx",
        cfgGadget = "core",
        cfgTarget = "self",
        cfgTargetFromCli = False,
        cfgAgent = "agent",
        cfgAgentFromCli = False,
        cfgAgents = ["agent"],
        cfgVerify = "",
        cfgApply = False
      }

commands :: [String]
commands =
  [ "--list",
    "repl",
    "config",
    "check",
    "clean",
    "install",
    "onepush",
    "uninstall",
    "surface",
    "resolve",
    "wires",
    "forks",
    "ship",
    "land",
    "crash",
    "safety-advance",
    "submit",
    "assist-submit",
    "github-remote-set",
    "github-push",
    "github-pull",
    "amalgamate",
    "accept-epoch",
    "promote",
    "ensure-agent-lane",
    "ensure-agent-lanes",
    "delete-agent-lane",
    "delete-agent-lanes",
    "create-agent-gizmo",
    "delete-gadget",
    "rename-gadget",
    "rename-gizmo",
    "rename-package",
    "check-collection-integrity",
    "merge-gizmo",
    "merge-gadget",
    "attach",
    "split-gadget",
    "detach",
    "divisions",
    "freshness",
    "refresh-all",
    "refresh-gizmo-path",
    "delete-gizmo-path",
    "check-gizmo-isolated",
    "create-gizmos-root",
    "move-gizmo",
    "collections",
    "descriptor-dependency-patch",
    "descriptor-exposed-module-patch",
    "cog-descriptor-edits",
    "cog-bootstrap-tiers",
    "cog-version-manifest",
    "module-create-patch",
    "module-delete-patch",
    "tool-path",
    "run-tool",
    "install-tools",
    "versions",
    "publish-plan",
    "publish-apply",
    "package-create-patch",
    "module-transfer-list",
    "module-transfer-audit",
    "module-transfer-audit-tree",
    "module-transfer-plan",
    "module-transfer-diff",
    "module-transfer-patch",
    "module-transfer-submit",
    "read-hs",
    "grep-hs",
    "read-project",
    "grep-project",
    "hs-diff",
    "hs-patch",
    "hs-submit",
    "hs-json-diff-submit",
    "hs-json-diff-apply",
    "hs-reconcile-submit",
    "hs-replace",
    "hs-replace-submit",
    "shielding-contract",
    "shielding-reject",
    "codebase-safety-status",
    "codebase-safety-advance"
  ]

dispatch :: Config -> String -> [String] -> IO String
dispatch config "config" [] =
  pure . unlines $
    [ "config=" ++ cfgFile config,
      "repo=" ++ cfgRepo config,
      "authority=" ++ cfgAuthority config,
      "consumer=" ++ cfgConsumer config,
      "runtime=" ++ cfgRuntime config,
      "elliot-wires=" ++ cfgElliotWires config,
      "gizmo=" ++ cfgGizmo config,
      "gadget=" ++ cfgGadget config,
      "target=" ++ cfgTarget config,
      "agent=" ++ cfgAgent config,
      "agents=" ++ unwords (cfgAgents config),
      "verify-command=" ++ cfgVerify config,
      "apply=" ++ show (cfgApply config)
    ]
dispatch config "check" [] =
  runRuntime config ["check", cfgAuthority config]
dispatch config "clean" args = cleanCommand runRuntime config args
dispatch config "install" args = installCommand runRuntime config args
dispatch config "onepush" args = runOnepush runRuntime config args
dispatch config "uninstall" args = uninstallCommand runRuntime config args
dispatch config "surface" [] =
  runRuntime config ["render-bin-surface", cfgAuthority config, cfgConsumer config]
dispatch config "resolve" [program] =
  runRuntime config ["resolve-program", cfgAuthority config, cfgConsumer config, program]
dispatch config "wires" args =
  runRuntime config (["run-program-in", cfgAuthority config, cfgConsumer config, "wires", cfgElliotWires config] ++ args)
dispatch config "codebase-safety-status" [] =
  runRuntime
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "wires",
      selfWiresRoot config,
      "--codebase-safety-status",
      gizmosRoot config
    ]
dispatch config "codebase-safety-advance" [] =
  advanceCodebaseSafety runRuntime config
dispatch config "codebase-safety-status" _ =
  pure "usage: elliot codebase-safety-status"
dispatch config "codebase-safety-advance" _ =
  pure "usage: elliot codebase-safety-advance"
dispatch config "forks" (repo : args) =
  runRuntime config (["run-program-in", cfgAuthority config, cfgConsumer config, "operations-hs", repo] ++ args)
-- Landing and crashing are composed in operations-hs, which owns the governed
-- repository. Elliot passes through, as it does for every other forks operation.
dispatch config "land" (gizmo : gadget : agent : patch : rest) =
  runForksGadget config "gadget-land" gizmo gadget agent patch rest
dispatch config "crash" (gizmo : gadget : agent : patch : rest) =
  runForksGadget config "gadget-crash" gizmo gadget agent patch rest
dispatch _ "land" _ =ÔÇª14334 tokens truncatedÔÇªit <json-diff-file>   land governed unified diff JSON via forks",
      "  hs-reconcile-submit <path.hs> <proposed> derive governed diff from full proposed file",
      "  scratch convention: .gremlin-scratch/<repo-relative.hs> for manual-edit recovery",
      "  hs-replace <path.hs> <find> <replace>  StrReplace-style diff preview (unique match)",
      "  hs-replace-submit ...                  land StrReplace-style edit via forks",
      "codebase-safety (preliminary v1; installer blocks on drift without Elliot stamp):",
      "  codebase-safety-status                 show recorded vs live .hs fingerprint",
      "  codebase-safety-advance                record stamp after Elliot lands edits",
      "  clean [gadget]         strip dist-newstyle/bin dirs (whole gizmo, or one gadget)",
      "  install [gadget]       inverse of clean: rebuild (bootstrap + onepush)",
      "  uninstall [gadget]     run gadget uninstaller on target (or named gadget)",
      "  restart                respawn repl from installed bin/elliot.exe after self-install",
      "cli flags (before the command; do not persist except in repl agent/target):",
      "  --config <file>        elliot config (default: elliot.config)",
      "  --authority <file>     .gadgets authority for this invocation",
      "  --target <gadget>      gadget name for onepush/install/clean/uninstall",
      "  --agent <name>         agent name (required for submit/accept-epoch; persisted via 'agent')",
      "  --repo <path>          repository root for forks land/read (overrides repo= for this invocation)",
      "composition (gizmos-wide under machine.gizmos/; gizmo-runtime does structural work):",
      "  operating authority (--authority, default elliot.config) is the fold/split target;",
      "  sibling .gizmo folders are discovered via 'gizmos', not 'targets'.",
      "  create-agent-gizmo <name> <engine>       scaffold a new sibling gizmo under machine.gizmos",
      "  merge-gizmo <source.gizmo>               fold sibling <source.gizmo> into the operating",
      "                                           gizmo; source must already use-gizmo target",
      "  attach <source.gizmo>                    inverse of detach (alias: merge-gizmo)",
      "  merge-gadget <source.gadgets> <gadget>   move one gadget from <source.gadgets> into the",
      "                                           operating authority; gizmos must already be",
      "                                           junctioned (use-gizmo); run 'gadgets <ref>' first",
      "  divisions                              list merge-restorable splits (inverse of attach/merge)",
      "  freshness [gadget]                     check installed bin artefacts vs source timestamps",
      "  refresh-all [gizmos]                   rebuild stale/missing bins via gate onepush",
      "                                         (gizmos = whole machine.gizmos/ collection)",
      "  detach <gadget>                          split <gadget> out of the operating authority",
      "                                           into a new sibling gizmo; junctions back to the",
      "                                           operating gizmo for libs and programs",
      "                                           (alias: split-gadget)",
      "  refresh-gizmo-path <path.gizmo>          regenerate a sibling gizmo's wiring in place",
      "  delete-gizmo-path <path.gizmo>           safely remove a sibling gizmo folder",
      "  check-gizmo-isolated <path.gizmo>        verify only machine imports; no sibling imports it",
      "  create-gizmos-root <name.gizmos> [machine|micron]",
      "                                           machine copies machine.gizmo (default); micron",
      "                                           creates only bin/llambda-micron.exe",
      "  move-gizmo <path.gizmo> <name.gizmos>    isolation-checked move to another collection",
      "  help                   show this help",
      "  quit                   leave the repl"
    ]

statusText :: Config -> String
statusText config =
  unlines
    [ "agent=" ++ cfgAgent config,
      "target=" ++ cfgTarget config,
      "gizmo=" ++ cfgGizmo config,
      "gadget=" ++ cfgGadget config,
      "repo=" ++ (if null (cfgRepo config) then "(unset)" else cfgRepo config),
      "authority=" ++ cfgAuthority config,
      "operating-gizmo=" ++ takeFileName (takeDirectory (cfgAuthority config)),
      "gizmos-root=" ++ gizmosRoot config,
      "consumer=" ++ cfgConsumer config
    ]

-- Persist a single key=value into the config, replacing an existing key or
-- appending it. Keeps comments and other lines intact.
setConfigField :: FilePath -> String -> String -> IO ()
setConfigField configFile key value = do
  text <- readFile' configFile
  writeFile configFile (unlines (replaceOrAppend key value (lines text)))

replaceOrAppend :: String -> String -> [String] -> [String]
replaceOrAppend key value ls
  | any matches ls = map (\l -> if matches l then entry else l) ls
  | otherwise = ls ++ [entry]
  where
    entry = key ++ "=" ++ value
    matches l = trim (fst (break (== '=') l)) == key

loadConfig :: FilePath -> IO Config
loadConfig requested = do
  configFile <- canonicalizePath requested
  exists <- doesFileExist configFile
  unless exists (fail ("elliot config not found: " ++ configFile))
  text <- readFile' configFile
  let entries = map parseEntry (lines text)
      base = takeDirectory configFile
      field key fallback = case lookup key entries of
        Just value -> value
        Nothing -> fallback
      pathField key fallback = absolutize base (field key fallback)
  Config
    <$> pure configFile
    <*> pathField "repo" ""
    <*> pathField "authority" "elliot.gadgets"
    <*> pure (field "consumer" "elliot")
    <*> pathField "runtime" "../machine.gizmo/gizmos-and-gadgets.wires/bin/gizmo-runtime.exe"
    <*> pathField "elliot-wires" "elliot.wires"
    <*> pure (field "gizmo" "sbx")
    <*> pure (field "gadget" "core")
    <*> pure (field "target" "self")
    <*> pure False
    <*> pure (field "agent" "guy")
    <*> pure False
    <*> pure (words (field "agents" "ed edd eddy guy"))
    <*> pure (field "verify-command" "git diff --check")
    <*> pure (field "apply" "true" `elem` ["true", "True", "yes", "1"])

parseConfigArg :: [String] -> (FilePath, [String])
parseConfigArg ("--config" : file : rest) = (file, rest)
parseConfigArg args = ("elliot.config", args)

replOnlyCommands :: [String]
replOnlyCommands =
  [ "status",
    "agent",
    "target",
    "targets",
    "gizmos",
    "gadgets",
    "divisions",
    "help",
    "quit",
    "exit",
    "restart"
  ]

isKnownCliCommand :: String -> Bool
isKnownCliCommand cmd = cmd `elem` commands

parseInvocation :: [String] -> Either String (FilePath, CliOverrides, String, [String])
parseInvocation tokens =
  let (configFile, rest0) = extractConfigFile "elliot.config" tokens
      (overrides, rest1) = extractOverrides emptyOverrides rest0
   in case takeCommand rest1 of
        Left err -> Left err
        Right (command, rest2) -> Right (configFile, overrides, command, rest2)

extractConfigFile :: FilePath -> [String] -> (FilePath, [String])
extractConfigFile fallback tokens =
  case break (== "--config") tokens of
    (before, "--config" : file : after) -> (file, before ++ after)
    _ -> (fallback, tokens)

extractOverrides :: CliOverrides -> [String] -> (CliOverrides, [String])
extractOverrides acc tokens =
  case tokens of
    "--config" : _ : rest -> extractOverrides acc rest
    "--authority" : path : rest -> extractOverrides acc {overrideAuthority = Just path} rest
    "--target" : gadget : rest -> extractOverrides acc {overrideTarget = Just gadget} rest
    "--agent" : agent : rest -> extractOverrides acc {overrideAgent = Just agent} rest
    "--repo" : repo : rest -> extractOverrides acc {overrideRepo = Just repo} rest
    _ -> (acc, tokens)

takeCommand :: [String] -> Either String (String, [String])
takeCommand [] = Right ("repl", [])
takeCommand (cmd : rest)
  | isKnownCliCommand cmd = Right (cmd, rest)
  | otherwise =
      Left
        ( "unknown elliot command: "
            ++ cmd
            ++ "\ncommands: "
            ++ unwords commands
        )

withOverrides :: CliOverrides -> Config -> IO Config
withOverrides o config = do
  let base = takeDirectory (cfgFile config)
  auth <- case overrideAuthority o of
    Nothing -> pure (cfgAuthority config)
    Just path -> absolutize base path
  repo <- case overrideRepo o of
    Nothing -> pure (cfgRepo config)
    Just path -> absolutize base path
  pure
    config
      { cfgAuthority = auth,
        cfgTarget = maybe (cfgTarget config) id (overrideTarget o),
        cfgTargetFromCli = isJust (overrideTarget o),
        cfgAgent = maybe (cfgAgent config) id (overrideAgent o),
        cfgAgentFromCli = isJust (overrideAgent o),
        cfgRepo = repo
      }

requiresAgent :: String -> Bool
requiresAgent = (`elem` ["submit", "assist-submit", "module-transfer-patch", "module-transfer-submit"])

requiresAgents :: String -> Bool
requiresAgents = (`elem` ["amalgamate"])

requiresTarget :: String -> Bool
requiresTarget = (`elem` ["onepush"])

validateInvocation :: String -> Config -> IO ()
validateInvocation cmd config = do
  when (requiresAgent cmd && null (cfgAgent config)) $
    fail ("command '" ++ cmd ++ "' requires --agent <name> or agent= in config")
  when (requiresAgents cmd && null (cfgAgents config)) $
    fail ("command '" ++ cmd ++ "' requires agents= in config")
  when (requiresTarget cmd && null (cfgTarget config)) $
    fail ("command '" ++ cmd ++ "' requires --target <gadget> or target= in config")
  when (requiresTarget cmd && not (null (cfgTarget config))) $ do
    known <- gadgetNames config
    unless (cfgTarget config `elem` known) $
      fail
        ( "target '"
            ++ cfgTarget config
            ++ "' is not in the operating authority ("
            ++ unwords known
            ++ ")"
        )

installCommand :: Runner -> Config -> [String] -> IO String
installCommand runner config args = case args of
  (gadget : _) -> runner config ["install", cfgAuthority config, gadget]
  [] ->
    if cfgTargetFromCli config
      then runner config ["install", cfgAuthority config, cfgTarget config]
      else runner config ["install", cfgAuthority config]

cleanCommand :: Runner -> Config -> [String] -> IO String
cleanCommand runner config args = case args of
  (gadget : _) -> runner config ["clean", cfgAuthority config, gadget]
  [] ->
    if cfgTargetFromCli config
      then runner config ["clean", cfgAuthority config, cfgTarget config]
      else runner config ["clean", cfgAuthority config]

uninstallCommand :: Runner -> Config -> [String] -> IO String
uninstallCommand runner config args = case args of
  (gadget : _) -> runner config ["gadget-uninstall", cfgAuthority config, gadget]
  [] -> runner config ["gadget-uninstall", cfgAuthority config, cfgTarget config]

runOnepush :: Runner -> Config -> [String] -> IO String
runOnepush runner config args = do
  mIssue <- targetIssue config
  case mIssue of
    Just msg -> pure (msg ++ "\n")
    Nothing -> do
      let target = cfgTarget config
          selfTargeted = target == cfgConsumer config
      prep <-
        if selfTargeted
          then try selfInstallPrep :: IO (Either SomeException String)
          else pure (Right "")
      case prep of
        Left err -> pure ("self-install preparation failed: " ++ show err ++ "\n")
        Right note -> do
          out <- runner config (["gadget-onepush", cfgAuthority config, target] ++ args)
          pure (note ++ out)

selfInstallPrep :: IO String
selfInstallPrep = do
  exePath <- normalise <$> getExecutablePath
  let binDir = takeDirectory exePath
  if takeFileName binDir /= "bin"
    then pure ""
    else do
      let wiresRoot = takeDirectory binDir
          parked = wiresRoot </> "elliot.exe.parked"
      parkedExists <- doesFileExist parked
      when parkedExists $ do
        _ <- try (removeFile parked) :: IO (Either SomeException ())
        pure ()
      renamePath exePath parked
      pure ("self-install: parked running elliot at " ++ parked ++ "\n")

restartRepl :: FilePath -> Config -> IO Bool
restartRepl _configFile config = do
  exePath <- normalise <$> getExecutablePath
  installed <-
    absolutize (takeDirectory (cfgFile config)) (cfgElliotWires config </> "bin" </> "elliot.exe")
  let fileName = takeFileName exePath
      properPath =
        if ".parked" `isSuffixOf` fileName || ".old" `isSuffixOf` fileName
          then installed
          else if takeFileName (takeDirectory exePath) == "bin"
            then exePath
            else installed
  exists <- doesFileExist properPath
  if not exists
    then putStrLn ("restart: installed elliot not found at " ++ properPath) >> pure True
    else do
      _ <- spawnProcess properPath ["repl", "--config", cfgFile config]
      putStrLn ("restarted elliot from " ++ properPath)
      pure False

targetIssue :: Config -> IO (Maybe String)
targetIssue config = do
  let target = cfgTarget config
  if null target
    then
      pure
        ( Just
            "onepush requires a target; use 'target <gadget>' (run 'targets' for options)"
        )
    else do
      known <- gadgetNames config
      if target `elem` known
        then pure Nothing
        else
          pure
            ( Just
                ( "target '"
                    ++ target
                    ++ "' is not in the operating authority ("
                    ++ unwords known
                    ++ "); use 'target <gadget>' or --authority <sibling.gadgets> --target "
                    ++ target
                    ++ " onepush"
                )
            )

printTargetWarning :: Config -> IO ()
printTargetWarning config = do
  mIssue <- targetIssue config
  maybe (pure ()) putStrLn mIssue

onepushSucceeded :: String -> Bool
onepushSucceeded out =
  not (null out)
    && not (any (`isInfixOf` out) ["unknown gizmo-runtime", "refusing ", " exited with code "])

applyDetachRetarget :: FilePath -> Config -> String -> String -> IO [String]
applyDetachRetarget configFile config gadget out
  | cfgTarget config == gadget && "split gadget:" `isInfixOf` out = do
      setConfigField configFile "target" (cfgConsumer config)
      pure ["target was " ++ gadget ++ "; retargeted to " ++ cfgConsumer config]
  | otherwise = pure []

parseEntry :: String -> (String, String)
parseEntry line =
  let stripped = trim line
   in case stripped of
        "" -> ("", "")
        ('#' : _) -> ("", "")
        _ ->
          let (key, value0) = break (== '=') stripped
              value = case value0 of
                '=' : rest -> rest
                _ -> ""
           in (trim key, trim value)

absolutize :: FilePath -> FilePath -> IO FilePath
absolutize base path
  | null path = pure ""
  | isAbsolute path = canonicalizePath path
  | otherwise = canonicalizePath (base </> path)

requireRepo :: Config -> IO FilePath
requireRepo config
  | null (cfgRepo config) = fail ("elliot needs repo in " ++ cfgFile config ++ " or as the command argument")
  | otherwise = pure (cfgRepo config)

-- | The gizmos collection a versioning command operates over: the directory
-- holding the .gizmo folders, which is the parent of the operating gizmo.
-- | Where a gadget's program resolves at the top tier.
--
-- Asked of the gate, because a gadget's tools frequently live in another gadget
-- entirely and only the junction plan knows which.
resolveTopProgram :: Config -> String -> String -> IO FilePath
resolveTopProgram config gadget program =
  trimRight <$> runRuntime config ["resolve-program-path", cfgAuthority config, gadget, program]

-- | Run one tier's deploy script for every deployable package in a gadget.
installTier :: Config -> String -> ToolTier -> IO String
installTier config gadget tier = do
  roots <- gadgetDeployRoots config gadget
  if null roots
    then pure ("  no deployable package in " ++ gadget ++ "\n")
    else unlines <$> mapM (runDeployScript tier) roots

runDeployScript :: ToolTier -> FilePath -> IO String
runDeployScript tier packageRoot = do
  let script = deployScriptFor tier packageRoot
  present <- doesFileExist script
  if not present
    then pure ("  skipped, no " ++ takeFileName script ++ ": " ++ packageRoot)
    else do
      (code, out, err) <- readProcessWithExitCode "cmd" ["/c", script] ""
      case code of
        ExitSuccess -> pure ("  deployed " ++ tierName tier ++ ": " ++ packageRoot)
        ExitFailure n ->
          fail ("deploy failed for " ++ packageRoot ++ " (exit " ++ show n ++ ")\n" ++ out ++ err)

-- | Packages in a gadget that carry deploy scripts.
--
-- Located by finding the scripts, not by rediscovering packages: what can be
-- deployed is exactly what has a script.
gadgetDeployRoots :: Config -> String -> IO [FilePath]
gadgetDeployRoots config gadget = do
  out <- runRuntimeCapture config ["context", cfgAuthority config, gadget]
  case [trim (drop (length marker) (trim line)) | line <- lines out, marker `isPrefixOf` trim line] of
    (root : _) -> deployScriptRoots root
    [] -> fail ("cannot locate gadget root for " ++ gadget)
  where
    marker = "gadget-root: "

deployScriptRoots :: FilePath -> IO [FilePath]
deployScriptRoots root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      here <- doesFileExist (root </> "deploy-to-top.bat")
      entries <- listDirectory root
      nested <-
        fmap concat $
          mapM
            ( \entry ->
                if entry `elem` ["dist-newstyle", "bin", ".buttons", ".git"]
                  then pure []
                  else do
                    let child = root </> entry
                    isDir <- doesDirectoryExist child
                    if isDir then deployScriptRoots child else pure []
            )
            entries
      pure (if here then root : nested else nested)

collectionRootFor :: Config -> IO FilePath
collectionRootFor config = do
  authority <- makeAbsolute (cfgAuthority config)
  pure (takeDirectory (takeDirectory authority))

readNotesFile :: FilePath -> IO String
readNotesFile path = do
  exists <- doesFileExist path
  if not exists
    then pure ""
    else do
      text <- readFile path
      length text `seq` pure text

repoRootForTransfer :: Config -> IO FilePath
repoRootForTransfer config =
  if null (cfgRepo config)
    then getCurrentDirectory
    else pure (cfgRepo config)

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix value =
  if suffix `isSuffixOf` value
    then Just (take (length value - length suffix) value)
    else Nothing

trim :: String -> String
trim = trimRight . dropWhile (`elem` [' ', '\t'])

trimRight :: String -> String
trimRight = reverse . dropWhile (`elem` [' ', '\t', '\r', '\n']) . reverse
