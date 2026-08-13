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
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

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
    RouteOptout { routeOptoutOption = "safety-advance", routeOptoutReason = "records fingerprint stamp then lands all live-tree drift via forks scratchpads" }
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
dispatch _ "land" _ =
  pure "usage: elliot land <gizmo> <gadget> <agent> <patch.json> [--profile <profile>]\n"
dispatch _ "crash" _ =
  pure "usage: elliot crash <gizmo> <gadget> <agent> <patch.json> [--profile <profile>]\n"
dispatch config "ship" args =
  ship [] (gizmosRoot config) (listToMaybe args)
-- Accept everything: record the fingerprint stamp that waives the
-- source-change guard, then capture all governed live-tree drift into the
-- agent's scratchpads and land it, gadget by gadget. Builds nothing.
dispatch config "safety-advance" [] = do
  stamped <- advanceCodebaseSafety runRuntime config
  accepted <- acceptDrift runRuntime config
  pure (stamped ++ accepted)
dispatch _ "safety-advance" _ = pure "usage: elliot safety-advance\n"
dispatch config "submit" [jsonFile] =
  requireRepo config >>= \repo -> submit config repo jsonFile
dispatch config "submit" [jsonFile, repo] =
  submit config repo jsonFile
dispatch config "assist-submit" [jsonFile] =
  requireRepo config >>= \repo -> assistSubmit config repo jsonFile
dispatch config "assist-submit" [jsonFile, repo] =
  assistSubmit config repo jsonFile
dispatch config "github-remote-set" [repo, url] =
  githubRemoteSet config repo url
dispatch config "github-push" [] =
  requireRepo config >>= githubPush config
dispatch config "github-push" [repo] =
  githubPush config repo
dispatch config "github-pull" [] =
  requireRepo config >>= githubPull config
dispatch config "github-pull" [repo] =
  githubPull config repo
dispatch config "amalgamate" [] =
  requireRepo config >>= amalgamate config
dispatch config "amalgamate" [repo] =
  amalgamate config repo
dispatch config "accept-epoch" [] =
  requireRepo config >>= acceptEpoch config
dispatch config "accept-epoch" [repo] =
  acceptEpoch config repo
dispatch config "promote" [] =
  requireRepo config >>= promote config
dispatch config "promote" [repo] =
  promote config repo
dispatch config "ensure-agent-lane" [agent] = do
  repo <- requireRepo config
  ensureAgentLane config repo agent
dispatch config "ensure-agent-lane" _ =
  pure "usage: elliot --repo <repo> ensure-agent-lane <agent>  (gizmo= and gadget= from config)"
dispatch config "ensure-agent-lanes" agents
  | null agents =
      pure "usage: elliot --repo <repo> ensure-agent-lanes <agent>..."
  | otherwise = do
      repo <- requireRepo config
      outs <- mapM (ensureAgentLane config repo) agents
      pure (unlines outs)
dispatch config "delete-agent-lane" [agent] = do
  repo <- requireRepo config
  deleteAgentLane config repo agent
dispatch config "delete-agent-lane" _ =
  pure "usage: elliot --repo <repo> delete-agent-lane <agent>"
dispatch config "delete-agent-lanes" agents
  | null agents =
      pure "usage: elliot --repo <repo> delete-agent-lanes <agent>..."
  | otherwise = do
      repo <- requireRepo config
      outs <- mapM (deleteAgentLane config repo) agents
      pure (unlines outs)
dispatch config "create-agent-gizmo" [name, engine] =
  createAgentGizmo config name engine
dispatch config "delete-gadget" args =
  runRuntime config (["delete-gadget", cfgAuthority config] ++ args)
dispatch config "rename-gadget" args =
  runRuntime config (["rename-gadget", cfgAuthority config] ++ args)
dispatch config "rename-gizmo" args =
  runRuntime config (["rename-gizmo", cfgAuthority config] ++ args)
dispatch config "rename-package" args =
  runRuntime config (["rename-package", cfgAuthority config] ++ args)
dispatch config "check-collection-integrity" args =
  runRuntime config (["check-collection-integrity", cfgAuthority config] ++ args)
dispatch config "merge-gizmo" [path] =
  runRuntime config ["merge-gizmo", cfgAuthority config, path]
dispatch config "attach" [path] =
  runRuntime config ["merge-gizmo", cfgAuthority config, path]
dispatch config "merge-gadget" [sourceRef, gadget] = do
  resolved <- resolveAuthorityRef config sourceRef
  case resolved of
    Left err -> pure ("merge-gadget: " ++ err)
    Right sourceAuthority ->
      runRuntime config ["merge-gadget", cfgAuthority config, sourceAuthority, gadget]
dispatch config "split-gadget" [gadget] =
  splitGadget config gadget
dispatch config "detach" [gadget] =
  splitGadget config gadget
dispatch config "divisions" [] =
  runRuntime config ["discover-divisions", cfgAuthority config]
dispatch config "freshness" [] =
  runRuntime config ["check-install-freshness", cfgAuthority config, cfgTarget config]
dispatch config "freshness" [gadget] =
  runRuntime config ["check-install-freshness", cfgAuthority config, gadget]
dispatch config "refresh-all" [] =
  runRuntime config ["refresh-all", cfgAuthority config]
dispatch config "refresh-all" ["gizmos"] =
  runRuntime config ["refresh-collection", cfgAuthority config]
dispatch config "refresh-gizmo-path" [path] =
  runRuntime config ["refresh-gizmo-path", cfgAuthority config, path]
dispatch config "delete-gizmo-path" [path] =
  deleteGizmoPath config path
dispatch config "check-gizmo-isolated" [path] =
  runRuntime config ["check-gizmo-isolated", cfgAuthority config, path]
dispatch config "create-gizmos-root" [collection] =
  runRuntime config ["create-gizmos-root", cfgAuthority config, collection]
dispatch config "create-gizmos-root" [collection, mode] =
  runRuntime config ["create-gizmos-root", cfgAuthority config, collection, mode]
dispatch config "move-gizmo" [path, collection] =
  moveGizmoToCollection config path collection
dispatch config "collections" [] =
  collectionStatusText config
dispatch config "package-create-patch" [wiresRoot, packagePath, packageName, moduleName] = do
  repo <- repoRootForTransfer config
  createPackagePatch (cfgAgent config) repo wiresRoot packagePath packageName moduleName
dispatch _config "package-create-patch" _ =
  pure "usage: elliot package-create-patch <wires-root> <package-path> <package-name> <Module.Name>"
dispatch config "module-create-patch" [packageRoot, moduleName] = do
  repo <- repoRootForTransfer config
  createModulePatch (cfgAgent config) repo packageRoot moduleName
dispatch config "module-delete-patch" [packageRoot, moduleName] = do
  repo <- repoRootForTransfer config
  deleteModulePatch (cfgAgent config) repo packageRoot moduleName
dispatch config "tool-path" (gadget : program : flags) = do
  resolved <- resolveTopProgram config gadget program
  describeTool (tierFromFlags flags) gadget program resolved
dispatch config "run-tool" (gadget : program : rest) = do
  let (flags, passthrough) = splitToolArgs rest
  resolved <- resolveTopProgram config gadget program
  path <- requireTool (tierFromFlags flags) gadget program resolved
  (code, out, err) <- Cmd.readProcessWithExitCode path passthrough ""
  case code of
    ExitSuccess -> pure out
    ExitFailure _ -> do
      unless (null out) (RW.putStr out)
      unless (null err) (RW.putStr err)
      exitFailure
dispatch config "install-tools" (gadget : flags) = do
  outs <- mapM (installTier config gadget) (tiersToInstall flags)
  pure (renderInstallPlan gadget flags ++ concat outs)
dispatch _config "install-tools" _ =
  pure "usage: elliot install-tools <gadget> [--rebuild-bootstrap-tools]"
dispatch config "versions" [] = do
  root <- collectionRootFor config
  targets <- collectionTargets root
  rows <- mapM (\t -> do
                  records <- readManifest (targetManifest t)
                  pure (t, lookupRecord (targetLevel t) (targetName t) records))
               targets
  pure (renderVersions rows)
dispatch config "publish-plan" [] = do
  root <- collectionRootFor config
  renderPlan <$> planPublication root
dispatch config "publish-apply" [notesFile] = do
  root <- collectionRootFor config
  deviations <- planPublication root
  notesText <- readNotesFile notesFile
  outs <- applyPublication deviations (parseNotes notesText)
  pure (unlines (("published " ++ show (length deviations) ++ " target(s)") : outs))
dispatch config "publish-apply" [] = do
  root <- collectionRootFor config
  deviations <- planPublication root
  outs <- applyPublication deviations []
  pure (unlines (("published " ++ show (length deviations) ++ " target(s) without notes") : outs))
dispatch _config "publish-apply" _ =
  pure "usage: elliot publish-apply [<notes.json>]"
dispatch _config "module-delete-patch" _ =
  pure "usage: elliot module-delete-patch <package-root> <module-name>"
dispatch _config "module-create-patch" _ =
  pure "usage: elliot module-create-patch <package-root> <Module.Name>"
dispatch _config "cog-package-module-creation" [] =
  cogPackageModuleCreation
dispatch _config "cog-package-module-creation" _ =
  pure "usage: elliot cog-package-module-creation"
dispatch _config "cog-module-transfer-line-endings" [] =
  cogModuleTransferLineEndings
dispatch _config "cog-module-transfer-line-endings" _ =
  pure "usage: elliot cog-module-transfer-line-endings"
dispatch _config "cog-module-transfer-bindings" [] =
  cogModuleTransferBindings
dispatch _config "cog-module-transfer-bindings" _ =
  pure "usage: elliot cog-module-transfer-bindings"
dispatch _config "cog-bootstrap-tiers" [] =
  cogBootstrapTiers
dispatch _config "cog-bootstrap-tiers" _ =
  pure "usage: elliot cog-bootstrap-tiers"
dispatch _config "cog-version-manifest" [] =
  cogVersionManifest
dispatch _config "cog-version-manifest" _ =
  pure "usage: elliot cog-version-manifest"
dispatch _config "shielding-contract" [] =
  shieldingContractRoute
dispatch _config "shielding-contract" _ =
  pure "usage: elliot shielding-contract"
dispatch _config "shielding-reject" [] =
  shieldingRejectRoute
dispatch _config "shielding-reject" _ =
  pure "usage: elliot shielding-reject"
dispatch config "descriptor-dependency-patch" [packageRoot, descriptor, operation, dependency] = do
  repo <- repoRootForTransfer config
  descriptorDependencyPatch (cfgAgent config) repo packageRoot descriptor operation dependency
dispatch _config "descriptor-dependency-patch" _ =
  pure "usage: elliot descriptor-dependency-patch <package-root> <nut|cog> <add|remove> <dependency>"
dispatch config "descriptor-exposed-module-patch" [packageRoot, operation, moduleName] = do
  repo <- repoRootForTransfer config
  descriptorExposedModulePatch (cfgAgent config) repo packageRoot operation moduleName
dispatch _config "descriptor-exposed-module-patch" _ =
  pure "usage: elliot descriptor-exposed-module-patch <package-root> <add|remove> <Module.Name>"
dispatch _config "cog-descriptor-edits" [] =
  cogDescriptorEdits
dispatch _config "cog-descriptor-edits" _ =
  pure "usage: elliot cog-descriptor-edits"
dispatch _config "module-transfer-list" (path : _) =
  elliotModuleTransferList path
dispatch _config "module-transfer-list" _ =
  pure "usage: elliot module-transfer-list <hs-file>"
dispatch _config "module-transfer-audit" (path : _) =
  elliotModuleTransferAudit path
dispatch _config "module-transfer-audit" _ =
  pure "usage: elliot module-transfer-audit <hs-file>"
dispatch _config "module-transfer-audit-tree" (root : _) =
  elliotModuleTransferAuditTree root
dispatch _config "module-transfer-audit-tree" _ =
  pure "usage: elliot module-transfer-audit-tree <lib-dir>"
dispatch _config "module-transfer-plan" (source : targetModule : symbols) =
  elliotModuleTransferPlan source targetModule symbols
dispatch _config "module-transfer-plan" _ =
  pure "usage: elliot module-transfer-plan <source-hs> <target-module> <selector> [<selector>...]  (selector: symbol | lines:START-END | @START-END)"
dispatch _config "module-transfer-diff" (source : targetModule : symbols) =
  elliotModuleTransferDiff source targetModule symbols
dispatch _config "module-transfer-diff" _ =
  pure "usage: elliot module-transfer-diff <source-hs> <target-module> <selector> [<selector>...]"
dispatch config "module-transfer-patch" (source : targetModule : symbols) = do
  repo <- repoRootForTransfer config
  elliotModuleTransferPatch (cfgAgent config) repo source targetModule symbols
dispatch config "module-transfer-patch" _ =
  pure "usage: elliot module-transfer-patch <source-hs> <target-module> <selector> [<selector>...]"
dispatch config "module-transfer-submit" (source : targetModule : symbols) = do
  repo <- requireRepo config
  elliotModuleTransferSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) source targetModule symbols
dispatch config "module-transfer-submit" _ =
  pure "usage: elliot module-transfer-submit <source-hs> <target-module> <selector> [<selector>...]"
dispatch config "read-hs" (path : _) = do
  repo <- repoRootForTransfer config
  elliotReadHs repo path
dispatch config "read-hs" _ =
  pure "usage: elliot read-hs <repo-relative.hs>"
dispatch config "grep-hs" (pattern : root : _) = do
  repo <- repoRootForTransfer config
  elliotGrepHs repo pattern (Just root)
dispatch config "grep-hs" (pattern : _) = do
  repo <- repoRootForTransfer config
  elliotGrepHs repo pattern Nothing
dispatch config "grep-hs" _ =
  pure "usage: elliot grep-hs <pattern> [<repo-relative-root>]"
dispatch config "read-project" (path : _) = do
  repo <- repoRootForTransfer config
  elliotReadProject repo path
dispatch config "read-project" _ =
  pure "usage: elliot read-project <repo-relative-project-descriptor>"
dispatch config "grep-project" (pattern : root : _) = do
  repo <- repoRootForTransfer config
  elliotGrepProject repo pattern (Just root)
dispatch config "grep-project" (pattern : _) = do
  repo <- repoRootForTransfer config
  elliotGrepProject repo pattern Nothing
dispatch config "grep-project" _ =
  pure "usage: elliot grep-project <pattern> [<repo-relative-root>]"
dispatch config "hs-diff" (path : proposed : _) = do
  repo <- repoRootForTransfer config
  elliotHsDiff repo path proposed
dispatch config "hs-diff" _ =
  pure "usage: elliot hs-diff <repo-relative.hs> <proposed-content-file>"
dispatch config "hs-patch" (path : proposed : title : _) = do
  repo <- repoRootForTransfer config
  elliotHsPatch (cfgAgent config) repo path proposed (Just title)
dispatch config "hs-patch" (path : proposed : _) = do
  repo <- repoRootForTransfer config
  elliotHsPatch (cfgAgent config) repo path proposed Nothing
dispatch config "hs-patch" _ =
  pure "usage: elliot hs-patch <repo-relative.hs> <proposed-content-file> [title]"
dispatch config "hs-submit" (path : proposed : title : _) = do
  repo <- requireRepo config
  elliotHsSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) path proposed (Just title)
dispatch config "hs-submit" (path : proposed : _) = do
  repo <- requireRepo config
  elliotHsSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) path proposed Nothing
dispatch config "hs-submit" _ =
  pure "usage: elliot hs-submit <repo-relative.hs> <proposed-content-file> [title]"
dispatch config "hs-json-diff-submit" (diffFile : titleParts) = do
  repo <- requireRepo config
  let title = if null titleParts then Nothing else Just (unwords titleParts)
  elliotJsonDiffSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) diffFile title
dispatch config "hs-json-diff-submit" _ =
  pure "usage: elliot hs-json-diff-submit <json-diff-file> [title]"
dispatch config "hs-json-diff-apply" [diffFile] = do
  repo <- requireRepo config
  elliotJsonDiffApply repo diffFile
dispatch config "hs-json-diff-apply" _ =
  pure "usage: elliot hs-json-diff-apply <json-diff-file>"
dispatch config "hs-reconcile-submit" (path : proposed : titleParts) = do
  repo <- requireRepo config
  let title = if null titleParts then Nothing else Just (unwords titleParts)
  elliotReconcileSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) path proposed title
dispatch config "hs-reconcile-submit" _ =
  pure "usage: elliot hs-reconcile-submit <repo-relative.hs> <proposed-content-file> [title]"
dispatch config "hs-replace" (path : findFile : replaceFile : _) = do
  repo <- repoRootForTransfer config
  elliotHsReplace repo path findFile replaceFile
dispatch config "hs-replace" _ =
  pure "usage: elliot hs-replace <repo-relative.hs> <find-text-file> <replace-text-file>"
dispatch config "hs-replace-submit" (path : findFile : replaceFile : title : _) = do
  repo <- requireRepo config
  elliotHsReplaceSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) path findFile replaceFile (Just title)
dispatch config "hs-replace-submit" (path : findFile : replaceFile : _) = do
  repo <- requireRepo config
  elliotHsReplaceSubmit repo (cfgAgent config) (cfgApply config) (assistSubmit config repo) path findFile replaceFile Nothing
dispatch config "hs-replace-submit" _ =
  pure "usage: elliot hs-replace-submit <repo-relative.hs> <find-text-file> <replace-text-file> [title]"
dispatch _ option _ =
  pure ("unknown or malformed elliot command: " ++ option)

assistSubmit :: Config -> FilePath -> FilePath -> IO String
assistSubmit = assistSubmitWith runRuntime

assistSubmitWith :: Runner -> Config -> FilePath -> FilePath -> IO String
assistSubmitWith runner config repo jsonFile = do
  result <- submitWith runner config repo jsonFile
  pure ("assist-submit: ok\n" ++ result)

githubRemoteSet :: Config -> FilePath -> String -> IO String
githubRemoteSet config repo url = do
  out <-
    runRuntime
      config
      [ "run-program-in",
        cfgAuthority config,
        cfgConsumer config,
        "operations-hs",
        repo,
        "forks",
        "github-remote-set",
        url
      ]
  pure ("github-remote-set: ok\n" ++ out)

githubPush :: Config -> FilePath -> IO String
githubPush config repo = do
  out <-
    runRuntime
      config
      [ "run-program-in",
        cfgAuthority config,
        cfgConsumer config,
        "operations-hs",
        repo,
        "forks",
        "github-push"
      ]
  pure ("github-push: ok\n" ++ out)

githubPull :: Config -> FilePath -> IO String
githubPull config repo = do
  out <-
    runRuntime
      config
      [ "run-program-in",
        cfgAuthority config,
        cfgConsumer config,
        "operations-hs",
        repo,
        "forks",
        "github-pull"
      ]
  pure ("github-pull: ok\n" ++ out)

submit :: Config -> FilePath -> FilePath -> IO String
submit = submitWith runRuntime

submitWith :: Runner -> Config -> FilePath -> FilePath -> IO String
submitWith runner config repo jsonFile = do
  result <-
    runner
      config
      [ "run-program-in",
        cfgAuthority config,
        cfgConsumer config,
        "operations-hs",
        repo,
        "forks",
        "gadget-land-json-file",
        cfgGizmo config,
        cfgGadget config,
        cfgAgent config,
        jsonFile
      ]
  _ <- advanceCodebaseSafety runner config
  pure result

-- Create or refresh gadget-agents/<gizmo>/<gadget>/<agent> to current integration.
ensureAgentLane :: Config -> FilePath -> String -> IO String
ensureAgentLane config repo agent = do
  when (null (cfgGizmo config) || null (cfgGadget config)) $
    fail "ensure-agent-lane requires gizmo= and gadget= in elliot.config"
  runRuntime
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "operations-hs",
      repo,
      "forks",
      "ensure-agent-lane",
      cfgGizmo config,
      cfgGadget config,
      agent
    ]


-- Delete gadget-agents/<gizmo>/<gadget>/<agent> (remote and local).
deleteAgentLane :: Config -> FilePath -> String -> IO String
deleteAgentLane config repo agent = do
  when (null (cfgGizmo config) || null (cfgGadget config)) $
    fail "delete-agent-lane requires gizmo= and gadget= in elliot.config"
  runRuntime
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "operations-hs",
      repo,
      "forks",
      "delete-agent-lane",
      cfgGizmo config,
      cfgGadget config,
      agent
    ]

amalgamate :: Config -> FilePath -> IO String
amalgamate = amalgamateWith runRuntime

amalgamateWith :: Runner -> Config -> FilePath -> IO String
amalgamateWith runner config repo =
  runner config $
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "operations-hs",
      repo,
      "forks",
      "amalgamate-all",
      "--gadget",
      cfgGizmo config,
      cfgGadget config,
      "--agents"
    ]
      ++ cfgAgents config
      ++ ["--verify-command", cfgVerify config]
      ++ ["--apply" | cfgApply config]

acceptEpoch :: Config -> FilePath -> IO String
acceptEpoch = acceptEpochWith runRuntime

acceptEpochWith :: Runner -> Config -> FilePath -> IO String
acceptEpochWith runner config repo =
  runner
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "operations-hs",
      repo,
      "forks",
      "gadget-accept-epoch",
      cfgGizmo config,
      cfgGadget config,
      cfgAgent config
    ]

promote :: Config -> FilePath -> IO String
promote = promoteWith runRuntime

promoteWith :: Runner -> Config -> FilePath -> IO String
promoteWith runner config repo =
  runner
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "operations-hs",
      repo,
      "forks",
      "gadget-promote",
      cfgGizmo config,
      cfgGadget config
    ]

forksWith :: Runner -> Config -> FilePath -> [String] -> IO String
forksWith runner config repo args =
  runner config (["run-program-in", cfgAuthority config, cfgConsumer config, "operations-hs", repo] ++ args)

createAgentGizmo :: Config -> String -> String -> IO String
createAgentGizmo config name engine =
  runRuntime config ["create-agent-gizmo", cfgAuthority config, cfgConsumer config, name, engine]

deleteGizmoPath :: Config -> FilePath -> IO String
deleteGizmoPath config path =
  runRuntime config ["delete-gizmo-path", cfgAuthority config, path]

moveGizmoToCollection :: Config -> FilePath -> FilePath -> IO String
moveGizmoToCollection config path collection = do
  out <- runRuntime config ["move-gizmo", cfgAuthority config, path, collection]
  pure $
    out
      ++ unlines
        [ "",
          "next: run installer in the destination collection, e.g.",
          "  " ++ normalise (takeDirectory (gizmosRoot config) </> collection </> "installer.bat")
        ]

-- Detach a gadget into its own sibling gizmo. The structural work is the gate's
-- split-gadget; elliot refuses to detach the interface gadget and retargets a
-- stale persisted target when the detached gadget was the onepush target.
splitGadget :: Config -> String -> IO String
splitGadget config gadget = do
  out <- runDetach runRuntime config gadget
  msgs <- applyDetachRetarget (cfgFile config) config gadget out
  mapM_ RW.putStrLn msgs
  pure out

runDetach :: Runner -> Config -> String -> IO String
runDetach runner config gadget
  | gadget == cfgConsumer config =
      pure ("refusing to detach the interface gadget elliot runs from: " ++ gadget)
  | otherwise = runner config ["split-gadget", cfgAuthority config, gadget]

runRuntime :: Config -> [String] -> IO String
runRuntime config args = do
  (code, out, err) <- Cmd.readProcessWithExitCode (cfgRuntime config) args ""
  case code of
    ExitSuccess -> pure (trimRight out)
    ExitFailure _ -> do
      unless (null out) (RW.putStr out)
      unless (null err) (RW.putStr err)
      exitFailure

-- Non-exiting runtime call: the REPL must survive a failed command.
runRuntimeCapture :: Config -> [String] -> IO String
runRuntimeCapture config args = do
  (_, out, err) <- Cmd.readProcessWithExitCode (cfgRuntime config) args ""
  pure (out ++ err)

-- The valid onepush targets: gadget names in the authority. The inspect dump also
-- lists each gadget's exposed programs; only the gadgets themselves are targets.
-- A gadget line looks like "  - <name> root=...".
gadgetNames :: Config -> IO [String]
gadgetNames config = do
  out <- runRuntimeCapture config ["inspect", cfgAuthority config]
  pure (parseGadgetLines out)

parseGadgetLines :: String -> [String]
parseGadgetLines out =
  [ name
  | line <- lines out,
    " root=" `isInfixOf` line,
    let stripped = dropWhile (== ' ') line,
    take 2 stripped == "- ",
    let name = takeWhile (/= ' ') (drop 2 stripped),
    not (null name)
  ]

-- Interactive REPL. Primary agent use: Forks landing (submit, amalgamate, promote).
-- onepush/install/uninstall are mechanical gizmo-runtime passthrough for gadget
-- lifecycle - not Atlas/Dexter job control. Elliot.Repl owns line editing and completion.
runRepl :: FilePath -> IO String
runRepl configFile =
  Repl.runRepl
    Repl.ReplConfig
      { Repl.replGreeting = "elliot repl - type 'help' for commands, 'quit' to leave.",
        Repl.replPrompt = elliotPrompt configFile,
        Repl.replComplete = replCompletions configFile,
        Repl.replHandle = handleReplLine configFile
      }

elliotPrompt :: FilePath -> IO String
elliotPrompt configFile = do
  config <- loadConfig configFile
  printTargetWarning config
  pure ("elliot(" ++ cfgAgent config ++ " -> " ++ cfgTarget config ++ ")> ")

handleReplLine :: FilePath -> String -> Repl.ReplInput Repl.ReplStep
handleReplLine configFile line = do
  config <- liftIO (loadConfig configFile)
  let trimmed = trim line
   in if null trimmed
        then pure Repl.ReplContinue
        else case parseReplLine trimmed of
          ("submit-paste", _) ->
            liftIO (forksSubmitIssue config) >>= \mIssue -> case mIssue of
              Just msg -> liftIO (RW.putStrLn msg) >> pure Repl.ReplContinue
              Nothing -> boolStep <$> replSubmitPasteInputT config
          ("submit", rest) ->
            if null rest
              then liftIO (RW.putStrLn "submit: usage: submit <json-file>") >> pure Repl.ReplContinue
              else boolStep <$> liftIO (replSubmitFile config rest)
          ("assist-submit", rest) ->
            if null rest
              then liftIO (RW.putStrLn "assist-submit: usage: assist-submit <json-file>") >> pure Repl.ReplContinue
              else boolStep <$> liftIO (replAssistSubmitFile config rest)
          _ -> boolStep <$> liftIO (replCommand configFile config (words line))

boolStep :: Bool -> Repl.ReplStep
boolStep True = Repl.ReplContinue
boolStep False = Repl.ReplStop "elliot repl closed"

-- Context-aware completion: the first word completes over the repl commands;
-- argument positions complete over live authority state (gadget names) or the
-- sibling .gizmo folders of the gizmos root. Completion must never break the
-- repl, so any failure collapses to no candidates.
replCompletions :: FilePath -> String -> String -> IO [String]
replCompletions configFile beforeReversed word = do
  attempted <-
    try (candidatesFor configFile (words (reverse beforeReversed)))
      :: IO (Either SomeException [String])
  let candidates = either (const []) id attempted
  pure [candidate | candidate <- candidates, word `isPrefixOf` candidate]

candidatesFor :: FilePath -> [String] -> IO [String]
candidatesFor configFile priorWords = case priorWords of
  [] -> pure replCommandNames
  (cmd : args) -> argumentCandidates configFile cmd (length args + 1) args

replCommandNames :: [String]
replCommandNames =
  [ "status",
    "agent",
    "target",
    "targets",
    "gizmos",
    "gadgets",
    "onepush",
    "clean",
    "install",
    "uninstall",
    "submit",
    "submit-paste",
    "assist-submit",
    "forks",
    "amalgamate",
    "accept-epoch",
    "promote",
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
    "restart",
    "help",
    "quit"
  ]

argumentCandidates :: FilePath -> String -> Int -> [String] -> IO [String]
argumentCandidates configFile cmd position priorArgs = do
  config <- loadConfig configFile
  case (cmd, position) of
    ("target", 1) -> gadgetNames config
    ("detach", 1) -> gadgetNames config
    ("split-gadget", 1) -> gadgetNames config
    ("clean", 1) -> gadgetNames config
    ("install", 1) -> gadgetNames config
    ("uninstall", 1) -> gadgetNames config
    ("merge-gizmo", 1) -> siblingGizmos config
    ("attach", 1) -> siblingGizmos config
    ("refresh-gizmo-path", 1) -> siblingGizmos config
    ("delete-gizmo-path", 1) -> siblingGizmos config
    ("check-gizmo-isolated", 1) -> siblingGizmos config
    ("move-gizmo", 1) -> siblingGizmos config
    ("move-gizmo", 2) -> siblingCollections config
    ("gadgets", 1) -> gadgetAuthorityRefs config
    ("merge-gadget", 1) -> gadgetAuthorityRefs config
    ("merge-gadget", 2) -> case priorArgs of
      [sourceRef] -> gadgetsInAuthorityRef config sourceRef
      _ -> pure []
    ("agent", 1) -> pure (cfgAgents config)
    ("uninstall", 1) -> gadgetNames config
    ("freshness", 1) -> gadgetNames config
    ("refresh-all", 1) -> pure ["gizmos"]
    _ -> pure []

-- The gizmos collection root: the parent of the gizmo folder holding the
-- operating authority.
gizmosRoot :: Config -> FilePath
gizmosRoot config = takeDirectory (takeDirectory (cfgAuthority config))

-- | Run one of the composed gadget operations in operations-hs.
--
-- The collection root is passed as an argument as well as being the working
-- directory, because the operation spends most of its stages inside a dedicated
-- clone and still has to know which tree to write back to at the end.
runForksGadget :: Config -> String -> String -> String -> String -> FilePath -> [String] -> IO String
runForksGadget config operation gizmo gadget agent patch rest = do
  let root = gizmosRoot config
  absolutePatch <- makeAbsolute patch
  runRuntime
    config
    ( [ "run-program-in",
        cfgAuthority config,
        cfgConsumer config,
        "operations-hs",
        root,
        operation,
        root,
        gizmo,
        gadget,
        agent,
        absolutePatch
      ]
        ++ rest
    )

selfWiresRoot :: Config -> FilePath
selfWiresRoot config = gizmosRoot config </> "machine.gizmo" </> "self.wires"

advanceCodebaseSafety :: Runner -> Config -> IO String
advanceCodebaseSafety runner config =
  runner
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "wires",
      selfWiresRoot config,
      "--codebase-safety-advance",
      gizmosRoot config
    ]

-- | Land every governed live-tree edit through the forks scratchpad route.
acceptDrift :: Runner -> Config -> IO String
acceptDrift runner config =
  runner
    config
    [ "run-program-in",
      cfgAuthority config,
      cfgConsumer config,
      "operations-hs",
      gizmosRoot config,
      "drift-accept",
      cfgAgent config
    ]

workspaceParent :: Config -> FilePath
workspaceParent config = takeDirectory (gizmosRoot config)

-- Sibling *.gizmos collection folders beside the operating collection.
siblingCollections :: Config -> IO [String]
siblingCollections config = do
  let parent = workspaceParent config
      here = takeFileName (gizmosRoot config)
  exists <- doesDirectoryExist parent
  if not exists
    then pure [here]
    else do
      entries <- listDirectory parent
      dirs <- filterM (\entry -> doesDirectoryExist (parent </> entry)) entries
      let collections = [entry | entry <- dirs, ".gizmos" `isSuffixOf` entry]
      pure (nub (here : collections))

collectionStatusText :: Config -> IO String
collectionStatusText config = do
  collections <- siblingCollections config
  let parent = workspaceParent config
      here = takeFileName (gizmosRoot config)
  pure $
    unlines
      ( [ "workspace parent: " ++ parent,
          "operating collection: " ++ here,
          "collections:"
        ]
          ++ [ "  " ++ c ++ (if c == here then " (operating)" else "") | c <- collections]
      )

listCollections :: Config -> IO ()
listCollections config = RW.putStr =<< collectionStatusText config

-- Sibling .gizmo folder names (excluding the operating gizmo); the gate resolves
-- these relative names against the gizmos root.
siblingGizmos :: Config -> IO [String]
siblingGizmos config = do
  let root = gizmosRoot config
      own = takeFileName (takeDirectory (cfgAuthority config))
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      entries <- listDirectory root
      dirs <- filterM (\entry -> doesDirectoryExist (root </> entry)) entries
      pure [entry | entry <- dirs, ".gizmo" `isSuffixOf` entry, entry /= own]

-- Absolute authority paths of sibling gizmos. merge-gadget's source argument is
-- resolved by the gate against its own working directory, so relative names are
-- not safe here.
siblingAuthorities :: Config -> IO [FilePath]
siblingAuthorities config = do
  gizmos <- siblingGizmos config
  filterM
    doesFileExist
    [gizmosRoot config </> g </> (dropExtension g ++ ".gadgets") | g <- gizmos]

-- Gadget names of an arbitrary authority file (completes merge-gadget's gadget).
authorityGadgetNames :: Config -> FilePath -> IO [String]
authorityGadgetNames config authority = do
  out <- runRuntimeCapture config ["inspect", authority]
  pure (parseGadgetLines out)

-- Gadgets declared in a single .gadgets file. Unlike inspect, this ignores
-- use-gizmo imports so sibling listings stay local to each external gizmo.
localAuthorityGadgetNames :: FilePath -> IO [String]
localAuthorityGadgetNames authority = do
  text <- RW.readFileStrict authority
  pure
    [ gadget
    | line <- lines text,
      let stripped = words (takeWhile (/= '#') line),
      ("gadget" : gadget : _) <- [stripped]
    ]

-- Tab-completion and discovery refs for a .gadgets file or .gizmo folder.
gadgetAuthorityRefs :: Config -> IO [String]
gadgetAuthorityRefs config = do
  siblings <- siblingGizmos config
  pure (nub ("operating" : siblings ++ map authorityRefForGizmo siblings))

authorityRefForGizmo :: String -> String
authorityRefForGizmo gizmoDir =
  let name = dropExtension gizmoDir
   in ".." </> gizmoDir </> (name ++ ".gadgets")

-- Resolve operating | <gizmo.gizmo> | <path.gadgets> to a canonical authority file.
resolveAuthorityRef :: Config -> String -> IO (Either String FilePath)
resolveAuthorityRef config ref
  | null ref || ref == "operating" = Right <$> canonicalizePath (cfgAuthority config)
  | otherwise = findExistingAuthority (authorityRefCandidates config ref)

authorityRefCandidates :: Config -> String -> [FilePath]
authorityRefCandidates config ref =
  nub $
    [ ref
    , operatingDir </> ref
    , collection </> ref
    , authorityPathForRef ref
    , authorityPathForRef (collection </> ref)
    , authorityPathForRef (operatingDir </> ref)
    ]
  where
    operatingDir = takeDirectory (cfgAuthority config)
    collection = gizmosRoot config

authorityPathForRef :: FilePath -> FilePath
authorityPathForRef ref
  | ".gadgets" `isSuffixOf` ref = ref
  | ".gizmo" `isSuffixOf` ref =
      let name = dropExtension (takeFileName ref)
       in normalise (ref </> (name ++ ".gadgets"))
  | otherwise = normalise (ref ++ ".gizmo" </> (ref ++ ".gadgets"))

findExistingAuthority :: [FilePath] -> IO (Either String FilePath)
findExistingAuthority [] = pure (Left "no authority file found")
findExistingAuthority (candidate : rest) = do
  exists <- doesFileExist candidate
  if exists
    then Right <$> canonicalizePath candidate
    else findExistingAuthority rest

gadgetsInAuthorityRef :: Config -> String -> IO [String]
gadgetsInAuthorityRef config ref = do
  resolved <- resolveAuthorityRef config ref
  case resolved of
    Left _ -> pure []
    Right auth -> localAuthorityGadgetNames auth

authorityMergeArg :: Config -> FilePath -> IO String
authorityMergeArg config auth = do
  opAuth <- canonicalizePath (cfgAuthority config)
  authCanon <- canonicalizePath auth
  if authCanon == opAuth
    then pure (takeFileName opAuth)
    else do
      let gizmoDir = takeFileName (takeDirectory authCanon)
          name = dropExtension (takeFileName authCanon)
      pure (".." </> gizmoDir </> (name ++ ".gadgets"))

listGadgetsInAuthority :: Config -> Maybe String -> IO ()
listGadgetsInAuthority config mref = do
  let ref = maybe "" id mref
  resolved <- resolveAuthorityRef config ref
  case resolved of
    Left err -> RW.putStrLn ("gadgets: " ++ err)
    Right auth -> do
      gadgets <- localAuthorityGadgetNames auth
      mergeArg <- authorityMergeArg config auth
      gizmoLabel <- authorityGizmoLabel config auth
      RW.putStrLn ("authority: " ++ mergeArg ++ "  (" ++ gizmoLabel ++ ")")
      if null gadgets
        then RW.putStrLn "  (no gadgets declared in this authority)"
        else do
          RW.putStrLn "gadgets:"
          mapM_ (printGadgetMergeLine mergeArg) gadgets

authorityGizmoLabel :: Config -> FilePath -> IO String
authorityGizmoLabel config auth = do
  opAuth <- canonicalizePath (cfgAuthority config)
  authCanon <- canonicalizePath auth
  if authCanon == opAuth
    then pure "operating"
    else pure (takeFileName (takeDirectory authCanon))

printGadgetMergeLine :: String -> String -> IO ()
printGadgetMergeLine mergeArg gadget =
  RW.putStrLn ("  " ++ gadget ++ "    merge-gadget: merge-gadget " ++ mergeArg ++ " " ++ gadget)

-- Sibling gizmos live beside the operating gizmo under machine.gizmos/. After
-- detach they are no longer listed by 'targets', but each remains onepushable via
-- --authority and --target on a single elliot invocation.
listSiblingGizmos :: Config -> IO ()
listSiblingGizmos config = do
  siblings <- siblingGizmos config
  let collection = gizmosRoot config
      operating = takeFileName (takeDirectory (cfgAuthority config))
  RW.putStrLn ("gizmos collection: " ++ collection)
  RW.putStrLn ("operating gizmo: " ++ operating)
  if null siblings
    then RW.putStrLn "no sibling gizmos"
    else do
      RW.putStrLn "sibling gizmos (lifecycle passthrough via --authority/--target):"
      mapM_ (describeSiblingGizmo config) siblings

describeSiblingGizmo :: Config -> String -> IO ()
describeSiblingGizmo config gizmoDir = do
  let name = dropExtension gizmoDir
      auth = gizmosRoot config </> gizmoDir </> (name ++ ".gadgets")
      relAuth = ".." </> gizmoDir </> (name ++ ".gadgets")
  exists <- doesFileExist auth
  if not exists
    then RW.putStrLn ("  " ++ gizmoDir ++ "  (no authority file)")
    else do
      gadgets <- localAuthorityGadgetNames auth
      RW.putStrLn ("  " ++ gizmoDir)
      RW.putStrLn ("    authority: " ++ relAuth)
      if null gadgets
        then RW.putStrLn "    gadgets: (none)"
        else RW.putStrLn ("    gadgets: " ++ unwords gadgets ++ "  (run 'gadgets " ++ gizmoDir ++ "' for merge-gadget lines)")
      mapM_ (describeSiblingOnepush relAuth) gadgets

describeSiblingOnepush :: FilePath -> String -> IO ()
describeSiblingOnepush relAuth gadget =
  RW.putStrLn ("    onepush:   --authority " ++ relAuth ++ " --target " ++ gadget ++ " onepush")

parseReplLine :: String -> (String, String)
parseReplLine line =
  case break (`elem` [' ', '\t']) (trim line) of
    ("", _) -> ("", "")
    (cmd, rest) -> (cmd, trim rest)

forksSubmitIssue :: Config -> IO (Maybe String)
forksSubmitIssue config
  | null (cfgAgent config) =
      pure (Just "submit requires agent; use 'agent <name>' (run 'status' to inspect config)")
  | null (cfgRepo config) =
      pure (Just ("submit requires repo= in " ++ cfgFile config))
  | null (cfgGizmo config) || null (cfgGadget config) =
      pure (Just ("submit requires gizmo= and gadget= in " ++ cfgFile config))
  | otherwise = pure Nothing

forksRepoIssue :: Config -> IO (Maybe String)
forksRepoIssue config
  | null (cfgRepo config) =
      pure (Just ("forks requires repo= in " ++ cfgFile config))
  | otherwise = pure Nothing

forksAmalgamateIssue :: Config -> IO (Maybe String)
forksAmalgamateIssue config = do
  mRepo <- forksRepoIssue config
  case mRepo of
    Just err -> pure (Just err)
    Nothing
      | null (cfgAgents config) ->
          pure (Just ("amalgamate requires agents= in " ++ cfgFile config))
      | null (cfgGizmo config) || null (cfgGadget config) ->
          pure (Just ("amalgamate requires gizmo= and gadget= in " ++ cfgFile config))
      | otherwise -> pure Nothing

looksLikeRepo :: String -> Bool
looksLikeRepo candidate =
  isAbsolute candidate
    || any (== ':') candidate
    || '/' `elem` candidate
    || '\\' `elem` candidate
    || ".git" `isSuffixOf` candidate

parseForksRest :: Config -> String -> IO (Either String (FilePath, [String]))
parseForksRest config rest =
  let tokens = words rest
   in if null tokens
        then forksRepoIssue config >>= \mIssue -> case mIssue of
          Just err -> pure (Left err)
          Nothing -> pure (Right (cfgRepo config, []))
        else do
          let (headToken, tailTokens) = (head tokens, tail tokens)
          if looksLikeRepo headToken
            then pure (Right (headToken, tailTokens))
            else forksRepoIssue config >>= \mIssue -> case mIssue of
              Just err -> pure (Left err)
              Nothing -> pure (Right (cfgRepo config, tokens))

replSubmitFile :: Config -> FilePath -> IO Bool
replSubmitFile config path = do
  mIssue <- forksSubmitIssue config
  case mIssue of
    Just msg -> RW.putStrLn msg >> pure True
    Nothing -> do
      exists <- doesFileExist path
      if not exists
        then RW.putStrLn ("submit: file not found: " ++ path) >> pure True
        else do
          out <- submitWith runRuntimeCapture config (cfgRepo config) path
          RW.putStr out
          pure True

replAssistSubmitFile :: Config -> FilePath -> IO Bool
replAssistSubmitFile config path = do
  mIssue <- forksSubmitIssue config
  case mIssue of
    Just msg -> RW.putStrLn msg >> pure True
    Nothing -> do
      exists <- doesFileExist path
      if not exists
        then RW.putStrLn ("assist-submit: file not found: " ++ path) >> pure True
        else do
          out <- assistSubmitWith runRuntimeCapture config (cfgRepo config) path
          RW.putStr out
          pure True

replSubmitFromJson :: Config -> String -> IO ()
replSubmitFromJson config json =
  RW.withTempFilePath "elliot-patch-" $ \path -> do
    RW.writeFileTextAs path json
    out <- submitWith runRuntimeCapture config (cfgRepo config) path
    RW.putStr out

replSubmitPasteInputT :: Config -> Repl.ReplInput Bool
replSubmitPasteInputT config = do
  liftIO $
    RW.putStrLn
      "submit-paste: enter LS_FORK_JSON_PATCH_V1 JSON; finish with a lone '.' or 'EOF' on its own line."
  lines_ <- readPasteLines []
  if null lines_
    then liftIO (RW.putStrLn "submit-paste: no input") >> pure True
    else liftIO (replSubmitFromJson config (unlines lines_)) >> pure True

readPasteLines :: [String] -> Repl.ReplInput [String]
readPasteLines acc = do
  maybeLine <- Repl.promptLine "json> "
  case maybeLine of
    Nothing -> pure (reverse acc)
    Just line
      | trim line `elem` [".", "EOF"] -> pure (reverse acc)
      | otherwise -> readPasteLines (line : acc)

replAmalgamate :: Config -> IO Bool
replAmalgamate config = do
  mIssue <- forksAmalgamateIssue config
  case mIssue of
    Just msg -> RW.putStrLn msg >> pure True
    Nothing -> do
      out <- amalgamateWith runRuntimeCapture config (cfgRepo config)
      RW.putStr out
      pure True

replAcceptEpoch :: Config -> IO Bool
replAcceptEpoch config = do
  mIssue <- forksSubmitIssue config
  case mIssue of
    Just msg -> RW.putStrLn msg >> pure True
    Nothing -> do
      out <- acceptEpochWith runRuntimeCapture config (cfgRepo config)
      RW.putStr out
      pure True

replPromote :: Config -> IO Bool
replPromote config = do
  mIssue <- forksRepoIssue config
  case mIssue of
    Just msg -> RW.putStrLn msg >> pure True
    Nothing
      | null (cfgGizmo config) || null (cfgGadget config) ->
          RW.putStrLn ("promote requires gizmo= and gadget= in " ++ cfgFile config) >> pure True
      | otherwise -> do
          out <- promoteWith runRuntimeCapture config (cfgRepo config)
          RW.putStr out
          pure True

replForks :: Config -> String -> IO Bool
replForks config rest = do
  parsed <- parseForksRest config rest
  case parsed of
    Left err -> RW.putStrLn err >> pure True
    Right (_, []) ->
      RW.putStrLn "forks: usage: forks [repo] <operations-hs-args...> (e.g. forks replay-plan ...)" >> pure True
    Right (repo, args) -> do
      out <- forksWith runRuntimeCapture config repo args
      RW.putStr out
      pure True

replCommand :: FilePath -> Config -> [String] -> IO Bool
replCommand _ _ [] = pure True
replCommand _ _ ["quit"] = pure False
replCommand _ _ ["exit"] = pure False
replCommand _ _ ["help"] = RW.putStr replHelp >> pure True
replCommand _ config ["status"] = RW.putStr (statusText config) >> pure True
replCommand configFile _ ["agent", name] =
  setConfigField configFile "agent" name >> RW.putStrLn ("agent set to " ++ name) >> pure True
replCommand configFile config ["target", gadget] = do
  known <- gadgetNames config
  if gadget `elem` known
    then setConfigField configFile "target" gadget >> RW.putStrLn ("target set to " ++ gadget) >> pure True
    else RW.putStrLn ("not a gadget: " ++ gadget ++ " (run 'targets' for valid onepush targets: " ++ unwords known ++ ")") >> pure True
replCommand _ config ["targets"] = do
  known <- gadgetNames config
  RW.putStr (unlines ("onepush targets in authority:" : map ("  " ++) known))
  pure True
replCommand _ config ["gizmos"] = listSiblingGizmos config >> pure True
replCommand _ config ["collections"] = listCollections config >> pure True
replCommand _ config ["gadgets"] = listGadgetsInAuthority config Nothing >> pure True
replCommand _ config ["gadgets", ref] = listGadgetsInAuthority config (Just ref) >> pure True
replCommand _ config ("onepush" : rest) = do
  mIssue <- targetIssue config
  case mIssue of
    Just msg -> RW.putStrLn msg >> pure True
    Nothing -> do
      out <- runOnepush runRuntimeCapture config rest
      RW.putStr out
      when (onepushSucceeded out && cfgTarget config == cfgConsumer config) $
        RW.putStrLn "self-install: run 'restart' to switch to the freshly installed elliot"
      pure True
replCommand configFile config ["restart"] = restartRepl configFile config
replCommand _ config ["clean"] = do
  out <- cleanCommand runRuntimeCapture config []
  RW.putStr out
  pure True
replCommand _ config ["install"] = do
  out <- installCommand runRuntimeCapture config []
  RW.putStr out
  pure True
replCommand _ config ("clean" : gadget : extra) = do
  unless (null extra) (RW.putStrLn "note: extra clean arguments ignored")
  out <- cleanCommand runRuntimeCapture config [gadget]
  RW.putStr out
  pure True
replCommand _ config ("install" : gadget : extra) = do
  unless (null extra) (RW.putStrLn "note: extra install arguments ignored")
  out <- installCommand runRuntimeCapture config [gadget]
  RW.putStr out
  pure True
replCommand _ config ("uninstall" : rest) = do
  out <- uninstallCommand runRuntimeCapture config rest
  RW.putStr out
  pure True
replCommand _ config ["create-agent-gizmo", name, engine] =
  putRuntime config ["create-agent-gizmo", cfgAuthority config, cfgConsumer config, name, engine]
replCommand configFile config ["merge-gizmo", path] =
  replAttach configFile config path
replCommand configFile config ["attach", path] =
  replAttach configFile config path
replCommand _ config ["merge-gadget", sourceRef, gadget] = do
  resolved <- resolveAuthorityRef config sourceRef
  case resolved of
    Left err -> RW.putStrLn ("merge-gadget: " ++ err) >> pure True
    Right sourceAuthority ->
      putRuntime config ["merge-gadget", cfgAuthority config, sourceAuthority, gadget]
replCommand configFile config ["split-gadget", gadget] =
  replDetach configFile config gadget
replCommand configFile config ["detach", gadget] =
  replDetach configFile config gadget
replCommand _ config ["divisions"] =
  putRuntime config ["discover-divisions", cfgAuthority config]
replCommand _ config ["freshness"] =
  putRuntime config ["check-install-freshness", cfgAuthority config, cfgTarget config]
replCommand _ config ["freshness", gadget] =
  putRuntime config ["check-install-freshness", cfgAuthority config, gadget]
replCommand _ config ["refresh-all"] =
  putRuntime config ["refresh-all", cfgAuthority config]
replCommand _ config ["refresh-all", "gizmos"] =
  putRuntime config ["refresh-collection", cfgAuthority config]
replCommand _ config ["refresh-gizmo-path", path] =
  putRuntime config ["refresh-gizmo-path", cfgAuthority config, path]
replCommand _ config ["delete-gizmo-path", path] =
  putRuntime config ["delete-gizmo-path", cfgAuthority config, path]
replCommand _ config ["check-gizmo-isolated", path] =
  putRuntime config ["check-gizmo-isolated", cfgAuthority config, path]
replCommand _ config ["create-gizmos-root", collection] =
  putRuntime config ["create-gizmos-root", cfgAuthority config, collection]
replCommand _ config ["create-gizmos-root", collection, mode] =
  putRuntime config ["create-gizmos-root", cfgAuthority config, collection, mode]
replCommand _ config ["move-gizmo", path, collection] = do
  out <- moveGizmoToCollection config path collection
  RW.putStr out
  pure True
replCommand _ config ["amalgamate"] = replAmalgamate config
replCommand _ _ ("amalgamate" : _) =
  RW.putStrLn "amalgamate: no arguments in repl (repo/gizmo/gadget/agents come from config)" >> pure True
replCommand _ config ["accept-epoch"] = replAcceptEpoch config
replCommand _ _ ("accept-epoch" : _) =
  RW.putStrLn "accept-epoch: no arguments in repl (repo/gizmo/gadget/agent come from config)" >> pure True
replCommand _ config ["promote"] = replPromote config
replCommand _ _ ("promote" : _) =
  RW.putStrLn "promote: no arguments in repl (repo/gizmo/gadget come from config)" >> pure True
replCommand _ config ("forks" : rest) = replForks config (unwords rest)
replCommand _ _ xs =
  RW.putStrLn ("unknown repl command: " ++ unwords xs ++ " (try 'help')") >> pure True

-- Run a gate command from the repl, RW.print its output, keep the repl alive.
putRuntime :: Config -> [String] -> IO Bool
putRuntime config args = do
  out <- runRuntimeCapture config args
  RW.putStr out
  pure True

-- Attach (merge-gizmo) with inverse repl ergonomics: retarget to the merged
-- gadget when it lands back in the operating authority.
replAttach :: FilePath -> Config -> String -> IO Bool
replAttach configFile config path = do
  let base = takeFileName (normalise path)
      mergedName = maybe base id (stripSuffix ".gizmo" base)
  out <- runRuntimeCapture config ["merge-gizmo", cfgAuthority config, path]
  RW.putStr out
  when ("merged gizmo:" `isInfixOf` out && not (null mergedName)) $ do
    known <- gadgetNames config
    when (mergedName `elem` known) $ do
      setConfigField configFile "target" mergedName
      RW.putStrLn ("target retargeted to merged gadget " ++ mergedName)
  pure True

-- Detach (split-gadget) with the interface guards: never detach the gadget
-- elliot runs from, and retarget if the current onepush target just left the
-- authority.
replDetach :: FilePath -> Config -> String -> IO Bool
replDetach configFile config gadget
  | gadget == cfgConsumer config =
      RW.putStrLn ("refusing to detach the interface gadget elliot runs from: " ++ gadget) >> pure True
  | otherwise = do
      known <- gadgetNames config
      if gadget `notElem` known
        then RW.putStrLn ("not a gadget: " ++ gadget ++ " (run 'targets' for valid gadgets: " ++ unwords known ++ ")") >> pure True
        else do
          out <- runDetach runRuntimeCapture config gadget
          RW.putStr out
          msgs <- applyDetachRetarget configFile config gadget out
          mapM_ RW.putStrLn msgs
          pure True

replHelp :: String
replHelp =
  unlines
    [ "elliot = Forks landing gate for dexter-family agents (submit, amalgamate, promote).",
      "  Not atlas/dexter cognition. onepush/install = lifecycle passthrough only.",
      "elliot repl commands (tab completes, ambiguous tab lists options):",
      "  status                 show agent, target, operating gizmo, and gizmos root",
      "  agent <name>           set this agent's name (persisted to config)",
      "  target <gadget>        set gadget for lifecycle passthrough (persisted)",
      "  targets                list gadgets in the operating authority",
      "  gizmos                 list sibling .gizmo folders in the operating collection",
      "  collections            list sibling *.gizmos folders (isolation boundaries)",
      "  gadgets [ref]          list gadgets in an authority (for merge-gadget); ref is",
      "                         operating | <gizmo.gizmo> | <path.gadgets>; default operating",
      "  onepush [args...]      run onepush on the target gadget (e.g. onepush --install-only)",
      "collection lifecycle (these were loose .bat files; run/ now shims to them):",
      "  ship [outdir]          stage, clean and archive the collection as source only",
      "  land <gizmo> <gadget> <agent> <patch.json> [--profile p]   governed landing",
      "  crash <gizmo> <gadget> <agent> <patch.json> [--profile p]  land onto one lane only",
      "  safety-advance         record the waiver stamp, then land all live-tree drift",
      "forks (repo/gizmo/gadget/agent from elliot.config unless noted):",
      "  submit <json-file>     land LS_FORK_JSON_PATCH_V1 via gadget-land-json-file",
      "  submit-paste           paste multiline JSON; end with a lone '.' or 'EOF'",
      "  assist-submit <file>   same as submit, prefixed with assist-submit: ok (dexter parity)",
      "  amalgamate             capture agent diffs and replay against accepted target",
      "  accept-epoch           accept the current gadget epoch for this agent",
      "  promote                advance gadget integration when fresh and verified",
      "  ensure-agent-lane <agent>   create or refresh gadget lane for one agent",
      "  ensure-agent-lanes <a>...   create or refresh lanes for many agents",
      "  delete-agent-lane <agent>   delete one gadget agent lane",
      "  delete-agent-lanes <a>...   delete many gadget agent lanes",
      "  forks [repo] <args...> passthrough to operations-hs (repo optional; uses config)",
      "module-transfer (repo-relative hs paths; lands via forks, not hand-edits):",
      "  module-transfer-list <hs-file>",
      "  module-transfer-audit <hs-file>",
      "  module-transfer-audit-tree <lib-dir>",
      "  module-transfer-plan <source> <target-module> <selector>...",
      "  module-transfer-diff <source> <target-module> <selector>...",
      "  module-transfer-patch <source> <target-module> <selector>...  (LS_FORK_JSON_PATCH_V1)",
      "  module-transfer-submit <source> <target-module> <selector>... (assist-submit when apply=true)",
      "  selector: <symbol> | lines:START-END | @START-END (mixed in one command)",
      "hs file-edit (agents must not write .hs directly; use elliot + forks):",
      "  read-hs <repo-relative.hs>              numbered read (replaces direct file read)",
      "  grep-hs <pattern> [<root>]             search .hs under repo (replaces rg on sources)",
      "  read-project <descriptor>              numbered read for .nut/.cabal/.project metadata",
      "  grep-project <pattern> [<root>]        search governed Haskell project metadata",
      "  hs-diff <path.hs> <proposed-file>      unified diff before landing",
      "  hs-patch <path.hs> <proposed-file>     LS_FORK_JSON_PATCH_V1 (dry JSON)",
      "  hs-submit <path.hs> <proposed-file>    land via assist-submit (needs config repo+agent)",
      "  hs-json-diff-submit <json-diff-file>   land governed unified diff JSON via forks",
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
  text <- RW.readFileStrict configFile
  RW.writeFileTextAs configFile (unlines (replaceOrAppend key value (lines text)))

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
  text <- RW.readFileStrict configFile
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
    then RW.putStrLn ("restart: installed elliot not found at " ++ properPath) >> pure True
    else do
      _ <- Cmd.spawnProcess properPath ["repl", "--config", cfgFile config]
      RW.putStrLn ("restarted elliot from " ++ properPath)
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
  maybe (pure ()) RW.putStrLn mIssue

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
      (code, out, err) <- Cmd.readProcessWithExitCode "cmd" ["/c", script] ""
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
      text <- RW.readFileStrict path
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
