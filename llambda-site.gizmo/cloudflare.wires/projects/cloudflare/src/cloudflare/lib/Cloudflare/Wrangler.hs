module Cloudflare.Wrangler where

import Cloudflare.Config
import Cloudflare.Process
import Cloudflare.WranglerArgs

runNpxWrangler :: FilePath -> [String] -> IO CommandResult
runNpxWrangler workingDirectory args =
  runCommandIn workingDirectory "cmd" (["/c", "C:\\Program Files\\nodejs\\npx.cmd", "wrangler"] ++ args)

wranglerProjectList :: CloudflareConfig -> IO CommandResult
wranglerProjectList cfg =
  runNpxWrangler (cfWorkingDirectory cfg) ["pages", "project", "list"]

wranglerCreatePagesProject :: CloudflareConfig -> IO CommandResult
wranglerCreatePagesProject cfg =
  runNpxWrangler
    (cfWorkingDirectory cfg)
    [ "pages", "project", "create", cfProjectName cfg
    , "--production-branch", cfProductionBranch cfg
    ]

wranglerDeployPages :: CloudflareConfig -> FilePath -> IO CommandResult
wranglerDeployPages cfg deployDir =
  runNpxWrangler (cfWorkingDirectory cfg) (deployPagesArgs cfg deployDir)

wranglerDeploymentListJson :: CloudflareConfig -> IO CommandResult
wranglerDeploymentListJson cfg =
  runNpxWrangler (cfWorkingDirectory cfg) (deploymentListArgs cfg)
