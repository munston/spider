-- | Component gears for the llambda site examination.
--
-- A gear is a real source or function surface that must carry the mutual tokens
-- of a design decision. If an agent mocks one side, the link fails coherency;
-- if the floor is not met, the gearbox is incomplete. Mutation of a gear's text
-- in the maturity probe must make at least one link fail -- that is the mock
-- defence Merlin established for shielding, applied here to the site boundary.
module LlambdaBuilds.Gearbox where

import Data.List
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data GearLink = GearLink
  { linkName :: String,
    linkLeft :: String,
    linkRight :: String,
    linkTokens :: [String]
  }

data GearboxMaturity = GearboxMaturity
  { maturityGearCount :: Int,
    maturityGearFloor :: Int,
    maturityCoherenceFailures :: [String],
    maturityGearTexts :: [(String, String)],
    maturityMissingGears :: [String]
  }

siteGearFloor :: Int
siteGearFloor = 8

-- | Design decisions expressed as mutual tokens across neighbouring components.
siteGearLinks :: [GearLink]
siteGearLinks =
  [ GearLink
      "proforma-generate"
      "site-proforma"
      "site-generate"
      ["proformaPages"],
    GearLink
      "generate-auth"
      "site-generate"
      "site-auth-js"
      ["authJs"],
    GearLink
      "generate-crypto"
      "site-generate"
      "interaction-crypto"
      ["interactionCryptoJs"],
    GearLink
      "crypto-report"
      "interaction-crypto"
      "interactions-api"
      ["LLAMBDA_ENCRYPTED_RESULT_V1", "A256GCM"],
    GearLink
      "generate-chat"
      "site-generate"
      "site-chat"
      ["127.0.0.1:48731", "llambda-local-connector"],
    GearLink
      "worker-boundary"
      "interaction-bridge"
      "site-chat"
      ["127.0.0.1:48731"],
    GearLink
      "ship-strip"
      "builds-ship"
      "site-generate"
      ["public"],
    GearLink
      "local-verify"
      "site-verify"
      "site-auth-js"
      ["firebase.initializeApp"]
  ]

siteGearCandidates :: FilePath -> [(String, FilePath)]
siteGearCandidates root =
  [ ( "site-proforma",
      root
        </> "llambda-site.gizmo"
        </> "cloudflare.wires"
        </> "projects"
        </> "cloudflare"
        </> "src"
        </> "cloudflare"
        </> "lib"
        </> "Cloudflare"
        </> "Site"
        </> "Proforma.hs"
    ),
    ( "site-generate",
      root
        </> "llambda-site.gizmo"
        </> "cloudflare.wires"
        </> "projects"
        </> "cloudflare"
        </> "src"
        </> "cloudflare"
        </> "lib"
        </> "Cloudflare"
        </> "Site"
        </> "Generate.hs"
    ),
    ( "site-auth-js",
      root
        </> "llambda-site.gizmo"
        </> "cloudflare.wires"
        </> "projects"
        </> "cloudflare"
        </> "src"
        </> "cloudflare"
        </> "lib"
        </> "Cloudflare"
        </> "Site"
        </> "AuthJs.hs"
    ),
    ( "interaction-crypto",
      root
        </> "llambda-site.gizmo"
        </> "cloudflare.wires"
        </> "projects"
        </> "cloudflare"
        </> "src"
        </> "cloudflare"
        </> "lib"
        </> "Cloudflare"
        </> "Site"
        </> "InteractionCrypto.hs"
    ),
    ( "interactions-api",
      root </> "llambda-site.gizmo" </> "cloudflare.wires" </> "functions" </> "api" </> "interactions.js"
    ),
    ( "site-chat",
      root
        </> "llambda-site.gizmo"
        </> "cloudflare.wires"
        </> "projects"
        </> "cloudflare"
        </> "src"
        </> "cloudflare"
        </> "lib"
        </> "Cloudflare"
        </> "Site"
        </> "Html.hs"
    ),
    ( "interaction-bridge",
      root </> "llambda-site.gizmo" </> "cloudflare.wires" </> "functions" </> "api" </> "interaction-bridge.js"
    ),
    ( "builds-ship",
      root
        </> "llambda-site.gizmo"
        </> "llambda-builds.wires"
        </> "projects"
        </> "llambda-builds"
        </> "llambda-builds"
        </> "lib"
        </> "LlambdaBuilds.hs"
    ),
    ( "site-verify",
      root
        </> "llambda-site.gizmo"
        </> "cloudflare.wires"
        </> "projects"
        </> "cloudflare"
        </> "src"
        </> "cloudflare"
        </> "lib"
        </> "Cloudflare"
        </> "Site.hs"
    )
  ]

inspectSiteGearbox :: FilePath -> IO GearboxMaturity
inspectSiteGearbox root = do
  loaded <- mapM tryLoadGear (siteGearCandidates root)
  let present = [(label, text) | (label, Just text) <- loaded]
      missing = [label | (label, Nothing) <- loaded]
  pure
    GearboxMaturity
      { maturityGearCount = length present,
        maturityGearFloor = siteGearFloor,
        maturityCoherenceFailures = gearboxCoherenceFailures present,
        maturityGearTexts = present,
        maturityMissingGears = missing
      }

tryLoadGear :: (String, FilePath) -> IO (String, Maybe String)
tryLoadGear (label, path) = do
  exists <- doesFileExist path
  if not exists
    then pure (label, Nothing)
    else do
      text <- RW.readFileStrict path
      length text `seq` pure (label, Just text)

gearboxCoherenceFailures :: [(String, String)] -> [String]
gearboxCoherenceFailures texts = concatMap (linkFailures texts) siteGearLinks

linkFailures :: [(String, String)] -> GearLink -> [String]
linkFailures texts link =
  case (lookup (linkLeft link) texts, lookup (linkRight link) texts) of
    (Nothing, _) -> [linkName link ++ ": missing gear " ++ linkLeft link]
    (_, Nothing) -> [linkName link ++ ": missing gear " ++ linkRight link]
    (Just leftText, Just rightText) ->
      [ linkName link ++ ": incoherent mutual token " ++ token
        | token <- linkTokens link,
          not (token `isInfixOf` leftText && token `isInfixOf` rightText)
      ]

-- | Blanking a critical gear must make coherency fail. If it does not, the
-- gearbox cannot detect mocks and the examination is worthless.
gearboxMutationDetected :: GearboxMaturity -> Bool
gearboxMutationDetected maturity =
  let damaged =
        [ if label == "site-generate" then (label, "") else (label, text)
          | (label, text) <- maturityGearTexts maturity
        ]
   in not (null (gearboxCoherenceFailures damaged))
