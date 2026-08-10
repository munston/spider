-- | Site deployment and management for the llambda site.
--
-- This is the home for everything that knows about llambda-site specifically.
-- Elliot deliberately knows no product: its @ship@ stages, cleans and archives
-- the collection, and the site's generated trees are named here rather than
-- there. Shipping the site is therefore Elliot's mechanism with this package's
-- knowledge passed into it, which is what the @extraStrip@ seam on
-- 'Elliot.Ship.ship' exists for.
--
-- Deploying and stopping the connector are not Elliot operations at all and
-- never were; they lived in loose .bat files at the collection root.
--
-- Examination cogs live here too: every public-boundary design decision that
-- eddy owns is inventory-linked to artefacts and component gears so mocks
-- cannot pass as implementations.
module LlambdaBuilds where

import Control.Monad
import qualified Elliot.Ship as Ship
import qualified LlambdaBuilds.Assurance as Assurance
import qualified LlambdaBuilds.Examination as Exam
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import qualified ReadWriteAndType.CommandProcessor as Cmd
data VerifiedRoute = VerifiedRoute
  { routeOption :: String,
    routeArgs :: [String],
    routePrecog :: String
  }
  deriving (Eq, Show)

data RouteOptout = RouteOptout
  { routeOptoutOption :: String,
    routeOptoutReason :: String
  }
  deriving (Eq, Show)

buildsCommands :: [String]
buildsCommands =
  [ "ship-site",
    "deploy-site",
    "kill-connector",
    "cog-exam-inventory",
    "cog-exam-site-gears",
    "cog-exam-artefacts",
    "cog-exam-ship-inputs",
    "cog-assurance-site",
    "cog-assurance-global"
  ]

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute
      { routeOption = "--list",
        routeArgs = [],
        routePrecog = "\\s -> \"ship-site\" `isInfixOf` s && \"cog-exam-inventory\" `isInfixOf` s"
      }
  , VerifiedRoute
      { routeOption = "cog-assurance-site",
        routeArgs = [],
        routePrecog = "\\s -> \"assurance-ledger:ok\" `isInfixOf` s && \"assurance-scope:site\" `isInfixOf` s && \"decision-count:10\" `isInfixOf` s"
      }
  , VerifiedRoute
      { routeOption = "cog-assurance-global",
        routeArgs = [],
        routePrecog = "\\s -> \"assurance-ledger:ok\" `isInfixOf` s && \"assurance-scope:global\" `isInfixOf` s"
      }
  ]
    ++ map liftRoute Exam.examinationRoutes

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout
      { routeOptoutOption = "deploy-site",
        routeOptoutReason = "requires GCLOUD_BUCKET and live generator; not a placeholder cog"
      },
    RouteOptout
      { routeOptoutOption = "ship-site",
        routeOptoutReason = "archives the collection; not exercised with placeholder args"
      },
    RouteOptout
      { routeOptoutOption = "kill-connector",
        routeOptoutReason = "destructively stops a user's running connector; connector process behavior belongs to its own cog"
      }
  ]

liftRoute :: Exam.VerifiedRoute -> VerifiedRoute
liftRoute r =
  VerifiedRoute
    { routeOption = Exam.routeOption r,
      routeArgs = Exam.routeArgs r,
      routePrecog = Exam.routePrecog r
    }

-- | Generated site output and package staging, relative to the collection.
--
-- These are produced by a site generate and must never reach a shipped archive.
-- They are listed here because they belong to this product, not to the machine
-- layer that does the shipping.
siteGeneratedDirs :: [FilePath]
siteGeneratedDirs =
  [ "llambda-site.gizmo" </> "cloudflare.wires" </> "public",
    "llambda-site.gizmo" </> "cloudflare.wires" </> "projects" </> "cloudflare" </> "src" </> "cloudflare" </> "public",
    "llambda-site.gizmo" </> "cloudflare.wires" </> ".msix",
    "llambda-site.gizmo" </> "cloudflare.wires" </> ".msi"
  ]

-- | Inputs a site shipment is worthless without.
siteRequiredFiles :: [FilePath]
siteRequiredFiles =
  ["llambda-site.gizmo" </> "cloudflare.wires" </> "site.proforma"]

siteRequiredDirs :: [FilePath]
siteRequiredDirs =
  ["assets" </> "site-images" </> "llambda"]

-- | Entry point named by go-is.
go :: String -> [String] -> IO String
go option args = run (option : args)

run :: [String] -> IO String
run [] = pure usage
run ("--list" : _) = pure (unlines buildsCommands)
run ("--help" : _) = pure usage
run ("ship-site" : args) = shipSite args
run ("kill-connector" : _) = killConnector
run ("deploy-site" : args) = deploySite args
run ("cog-assurance-site" : _) = Assurance.runAssurance "site"
run ("cog-assurance-global" : _) = Assurance.runAssurance "global"
run (option : args)
  | option `elem` map Exam.routeOption Exam.examinationRoutes =
      Exam.runExamination option args
run (command : _) =
  pure ("llambda-builds: not a builds command: " ++ command ++ "\n\n" ++ usage)

-- | Ship the collection as a site shipment.
--
-- The canonical inputs are checked against the live tree before anything is
-- staged, so a shipment that would be missing them fails immediately rather
-- than after copying the whole collection.
shipSite :: [String] -> IO String
shipSite args = do
  root <- collectionRoot
  forM_ siteRequiredFiles $ \relative -> do
    present <- doesFileExist (root </> relative)
    unless present (fail ("ship-site: missing " ++ relative))
  forM_ siteRequiredDirs $ \relative -> do
    present <- doesDirectoryExist (root </> relative)
    unless present (fail ("ship-site: missing " ++ relative))
  Ship.ship siteGeneratedDirs root (listToMaybe args)

-- | Generate the site and push it to the configured bucket.
--
-- The generator is the google-cloud-console program, reached as a vendored
-- binary beside this one rather than through cabal. Running it out of a build
-- directory would break its relative paths and is not how binaries run here.
deploySite :: [String] -> IO String
deploySite _ = do
  bucket <- lookupEnv "GCLOUD_BUCKET"
  target <- case bucket of
    Just value | not (null value) -> pure value
    _ -> fail "deploy-site: set GCLOUD_BUCKET"
  generator <- siblingProgram "googlecloudconsole"
  present <- doesFileExist generator
  unless present (fail ("deploy-site: generator not vendored: " ++ generator))
  runTool generator ["generate"]
  keyfile <- lookupEnv "GCLOUD_KEYFILE"
  case keyfile of
    Just path | not (null path) -> do
      hasKey <- doesFileExist path
      when hasKey (runTool "gcloud" ["auth", "activate-service-account", "--key-file=" ++ path])
    _ -> pure ()
  runTool "gsutil" ["-m", "rsync", "-r", "dist", "gs://" ++ target]
  pure ("deploy-site: pushed to gs://" ++ target ++ "\n")

-- | Stop the local connector if it is running.
--
-- A connector that is already stopped is success, not failure.
killConnector :: IO String
killConnector = do
  code <-
    Cmd.withCreateProcess
      (Cmd.proc "powershell" ["-NoProfile", "-NonInteractive", "-Command", stopCommand])
      (\_ _ _ handle -> Cmd.waitForProcess handle)
  pure $ case code of
    ExitSuccess -> "kill-connector: stopped\n"
    ExitFailure _ -> "kill-connector: not running\n"

stopCommand :: String
stopCommand = "Stop-Process -Name llambda-local-connector -Force -ErrorAction SilentlyContinue"

-- | The collection this binary was installed into.
--
-- The executable sits in <collection>/llambda-site.gizmo/llambda-builds.wires/bin,
-- so the collection is four levels above it.
collectionRoot :: IO FilePath
collectionRoot = do
  self <- getExecutablePath
  canonicalizePath (takeDirectory self </> ".." </> ".." </> "..")

siblingProgram :: String -> IO FilePath
siblingProgram program = do
  self <- getExecutablePath
  pure (takeDirectory self </> program <.> "exe")

listToMaybe :: [a] -> Maybe a
listToMaybe [] = Nothing
listToMaybe (x : _) = Just x

runTool :: FilePath -> [String] -> IO ()
runTool program args = do
  code <- Cmd.withCreateProcess (Cmd.proc program args) (\_ _ _ handle -> Cmd.waitForProcess handle)
  case code of
    ExitSuccess -> pure ()
    ExitFailure rc -> fail (takeFileName program ++ " failed with exit code " ++ show rc)

usage :: String
usage =
  unlines
    [ "llambda-builds -- site deployment and management for llambda-site",
      "",
      "  ship-site [outdir]     ship the collection, stripping generated site trees",
      "  deploy-site            generate the site and rsync it to GCLOUD_BUCKET",
      "  kill-connector         stop the local connector process if it is running",
      "  cog-exam-inventory     decision-to-artefact-to-cog-to-gear inventory",
      "  cog-exam-site-gears    component gearbox and mock-resistance for site boundary",
      "  cog-exam-artefacts     presence of inventory artefacts under eddy ownership",
      "  cog-exam-ship-inputs   required ship inputs are real paths, not mocks",
      "  cog-assurance-site     close site design markers against the assurance ledger",
      "  cog-assurance-global   require site, connector, and governance ledgers together",
      "",
      "Accelerator: forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json"
    ]
