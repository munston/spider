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

gearboxMutationDetected :: GearboxMaturity -> Bool
gearboxMutationDetected maturity =
  let damaged =
        [ if label == "shielding-scan" then (label, "") else (label, text)
          | (label, text) <- maturityGearTexts maturity
        ]
   in not (null (gearboxCoherenceFailures damaged))
