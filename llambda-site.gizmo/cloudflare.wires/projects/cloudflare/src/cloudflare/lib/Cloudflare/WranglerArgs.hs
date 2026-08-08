module Cloudflare.WranglerArgs where

import Cloudflare.Config

deployPagesArgs :: CloudflareConfig -> FilePath -> [String]
deployPagesArgs cfg deployDir =
  [ "pages", "deploy", deployDir
  , "--project-name", cfProjectName cfg
  , "--branch", cfProductionBranch cfg
  , "--commit-dirty=true"
  , "--commit-message", "Ship site from cloudflare.exe"
  ]

deploymentListArgs :: CloudflareConfig -> [String]
deploymentListArgs cfg =
  [ "pages", "deployment", "list"
  , "--project-name", cfProjectName cfg
  , "--environment", "production"
  , "--json"
  ]
