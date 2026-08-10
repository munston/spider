module Merlin.Scan.Gearbox where

import Data.List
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
    maturityGearTexts :: [(String, String)]
  }

shieldingGearFloor :: Int
shieldingGearFloor = 4

shieldingGearLinks :: [GearLink]
shieldingGearLinks =
  [ GearLink "parser-scan" "hsparse" "shielding-scan" ["parseHsHeader", "headerShieldingErrors"],
    GearLink "parser-contract" "hsparse" "wires-contract" ["parseHsHeader", "headerShieldingErrors"],
    GearLink "scan-contract" "shielding-scan" "wires-contract" ["checkShieldingScan", "--shielding-scan"],
    GearLink "contract-installer" "wires-contract" "installer" ["--shielding-contract"]
  ]

inspectShieldingGearbox :: [(String, FilePath)] -> IO GearboxMaturity
inspectShieldingGearbox paths = do
  texts <- mapM loadGear [(label, path) | (label, path) <- paths, not (null path)]
  pure
    GearboxMaturity
      { maturityGearCount = length texts,
        maturityGearFloor = shieldingGearFloor,
        maturityCoherenceFailures = gearboxCoherenceFailures texts,
        maturityGearTexts = texts
      }

loadGear :: (String, FilePath) -> IO (String, String)
loadGear (label, path) = do
  text <- RW.readFileStrict path
  pure (label, text)

gearboxCoherenceFailures :: [(String, String)] -> [String]
gearboxCoherenceFailures texts = concatMap (linkFailures texts) shieldingGearLinks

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

-- | Coherence failures against an explicit link set.
--
-- The shielding functions above fix their links; a second gearbox needs its
-- own. Taking the links as an argument is what lets one probe serve every
-- decision rather than each growing a private copy that drifts.
linkSetFailures :: [GearLink] -> [(String, String)] -> [String]
linkSetFailures links texts = concatMap (linkFailures texts) links

blankGearIn :: String -> [(String, String)] -> [(String, String)]
blankGearIn target texts =
  [if label == target then (label, "") else (label, text) | (label, text) <- texts]

-- | Gears whose erasure breaks nothing, and which therefore defend nothing.
--
-- Coherence is a statement about tokens, not about gears: a gear can be
-- declared, loaded and counted while no link constrains it, and the component
-- behind such a gear could be replaced by a mock without the gearbox noticing.
-- Blanking rather than deleting keeps the gear present and looked up, so what
-- fails is the token agreement itself rather than mere absence. Comparing
-- against the live baseline rather than zero keeps the question honest in a
-- gearbox that already has failures, where every gear would otherwise look
-- load-bearing because the failure list is never empty.
inertGearsFor :: [GearLink] -> [(String, String)] -> [String]
inertGearsFor links texts =
  let baseline = length (linkSetFailures links texts)
      damage label = length (linkSetFailures links (blankGearIn label texts))
   in [label | (label, _) <- texts, damage label <= baseline]

-- | No component is left where a mock would go unnoticed.
everyGearLoadBearing :: [GearLink] -> [(String, String)] -> Bool
everyGearLoadBearing links texts = not (null texts) && null (inertGearsFor links texts)

gearboxMutationDetected :: GearboxMaturity -> Bool
gearboxMutationDetected maturity =
  let damaged =
        [ if label == "shielding-scan" then (label, "") else (label, text)
          | (label, text) <- maturityGearTexts maturity
        ]
   in not (null (gearboxCoherenceFailures damaged))
