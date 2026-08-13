module Buttons
  ( ButtonRecord(..)
  , buttonDirectoryAnchor
  , packageRootAnchor
  , wiresRootAnchor
  , collectionRootAnchor
  , parseButtonRecord
  , validateButtonRecord
  , renderButtonRecord
  , renderParsedButtonRecord
  , resolveButtonRecord
  , verifiedRoutes
  , routeOptouts
  , go
  ) where

import Folders.Routes
import Data.Char
import Data.List
import System.FilePath

-- A .button is deliberately still a small show/read pair.  The strings inside
-- that pair are no longer permitted to freeze the machine which generated it.
-- Named anchors are expanded by buttons.exe against the .button being run.
data ButtonRecord =
  ButtonRecord
    { recordEndpoint :: FilePath
    , recordArgument :: String
    }
  deriving (Eq, Show, Read)

buttonDirectoryAnchor, packageRootAnchor, wiresRootAnchor, collectionRootAnchor :: String
buttonDirectoryAnchor = "{{button-dir}}"
packageRootAnchor = "{{package-root}}"
wiresRootAnchor = "{{wires-root}}"
collectionRootAnchor = "{{collection-root}}"

parseButtonRecord :: String -> Either String ButtonRecord
parseButtonRecord text =
  case reads text of
    [((endpoint, argument), rest)] | all isSpace rest ->
      Right (ButtonRecord endpoint argument)
    _ -> Left "Unable to parse .button as a Haskell (String, String) pair."

-- | Render a generated button without machine-specific paths.  Arguments are
-- supplied separately so paths containing spaces cannot be damaged by
-- 'unwords'.  Absolute paths are rejected at the producer boundary.
renderButtonRecord :: FilePath -> [String] -> Either String String
renderButtonRecord endpoint arguments = do
  renderParsedButtonRecord (ButtonRecord endpoint (unwords (map quoteArgument arguments)))

renderParsedButtonRecord :: ButtonRecord -> Either String String
renderParsedButtonRecord record@(ButtonRecord endpoint argument) = do
  validateButtonRecord record
  pure (show (endpoint, argument))

validateButtonRecord :: ButtonRecord -> Either String ()
validateButtonRecord (ButtonRecord endpoint argument) = do
  portable "endpoint" endpoint
  arguments <- parseArguments argument
  mapM_ (uncurry portableArgument) (zip [1 :: Int ..] arguments)
  where
    portable label value
      | containsMachinePath value = Left ("persisted .button " ++ label ++ " must be relocatable: " ++ value)
      | otherwise = rejectUnknownAnchorName value
    portableArgument index value
      | containsMachinePath value = Left ("persisted .button argument " ++ show index ++ " must be relocatable: " ++ value)
      | otherwise = rejectUnknownAnchorName value

containsMachinePath :: String -> Bool
containsMachinePath value = any candidate (zip (Nothing : map Just value) (tails value))
  where
    candidate (previous, rest) = boundary previous && machinePathStarts rest
    boundary Nothing = True
    boundary (Just character) = isSpace character || character `elem` ['=', '"', '\'', ';', ',']
    machinePathStarts (letter : ':' : separator : _) = isAlpha letter && separator `elem` ['\\', '/']
    machinePathStarts ('\\' : '\\' : _) = True
    machinePathStarts _ = False

rejectUnknownAnchorName :: String -> Either String ()
rejectUnknownAnchorName value =
  let known = [buttonDirectoryAnchor, packageRootAnchor, wiresRootAnchor, collectionRootAnchor, "{{destination}}"]
      withoutKnown = foldl' (\result anchor -> replaceAll anchor "" result) value known
  in if "{{" `isInfixOf` withoutKnown
       then Left ("unknown .button path anchor: " ++ value)
       else Right ()

-- | Resolve all anchors from the location of the button at the moment it is
-- run.  No checkout path is persisted in the generated artefact.
resolveButtonRecord :: FilePath -> ButtonRecord -> Either String (FilePath, [String])
resolveButtonRecord buttonPath (ButtonRecord endpoint argument) = do
  arguments <- parseArguments argument
  let absoluteButton = normalise buttonPath
      buttonDir = takeDirectory absoluteButton
      packageRoot = takeDirectory buttonDir
      wiresRoot = wiresRootFromPath absoluteButton
      collectionRoot = collectionRootFromPath absoluteButton
      anchors =
        [ (buttonDirectoryAnchor, buttonDir)
        , (packageRootAnchor, packageRoot)
        , (wiresRootAnchor, wiresRoot)
        , (collectionRootAnchor, collectionRoot)
        ]
      expandedEndpoint = expandAnchors anchors endpoint
      expandedArguments = map (expandAnchors anchors) arguments
      candidate = if isAbsolute expandedEndpoint then expandedEndpoint else buttonDir </> expandedEndpoint
  rejectUnknownAnchor expandedEndpoint
  mapM_ rejectUnknownAnchor expandedArguments
  pure (normalise candidate, map normalisePathArgument expandedArguments)

wiresRootFromPath :: FilePath -> FilePath
wiresRootFromPath path =
  let parts = splitDirectories (normalise path)
      wiresIndexes = [index | (index, part) <- zip [0 :: Int ..] parts, map toLower (takeExtension part) == ".wires"]
  in case reverse wiresIndexes of
       index : _ -> joinPath (take (index + 1) parts)
       _ -> takeDirectory (takeDirectory (takeDirectory path))

-- Scratchpads live below the source collection.  Taking the prefix before the
-- last *.gizmo component finds the scratchpad checkout rather than the outer
-- live *.gizmos directory.
collectionRootFromPath :: FilePath -> FilePath
collectionRootFromPath path =
  let parts = splitDirectories (normalise path)
      gizmoIndexes = [i | (i, part) <- zip [0 :: Int ..] parts, map toLower (takeExtension part) == ".gizmo"]
  in case reverse gizmoIndexes of
       index : _ -> joinPath (take index parts)
       [] -> wiresRootFromPath path

expandAnchors :: [(String, FilePath)] -> String -> String
expandAnchors anchors value = foldl' (\result (anchor, root) -> replaceAll anchor root result) value anchors

rejectUnknownAnchor :: String -> Either String ()
rejectUnknownAnchor value
  | "{{" `isInfixOf` value = Left ("unknown or unresolved .button path anchor: " ++ value)
  | otherwise = Right ()

normalisePathArgument :: String -> String
normalisePathArgument value
  | isAbsolute value = normalise value
  | otherwise = value

quoteArgument :: String -> String
quoteArgument value = '"' : concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape character = [character]

parseArguments :: String -> Either String [String]
parseArguments input = go (dropWhile isSpace input) []
  where
    go [] accumulated = Right (reverse accumulated)
    go remaining accumulated = do
      (argument, rest) <- parseArgument remaining
      go (dropWhile isSpace rest) (argument : accumulated)

    parseArgument ('"' : rest) = parseQuoted rest ""
    parseArgument rest = Right (parseUnquoted rest "")

    parseUnquoted [] accumulated = (reverse accumulated, [])
    parseUnquoted (character : rest) accumulated
      | isSpace character = (reverse accumulated, rest)
      | otherwise = parseUnquoted rest (character : accumulated)

    parseQuoted [] _ = Left "Unterminated quoted argument in .button record."
    parseQuoted ('"' : rest) accumulated = Right (reverse accumulated, rest)
    parseQuoted ('\\' : '"' : rest) accumulated = parseQuoted rest ('"' : accumulated)
    parseQuoted (character : rest) accumulated = parseQuoted rest (character : accumulated)

replaceAll :: String -> String -> String -> String
replaceAll needle replacement value
  | null needle = value
  | otherwise =
      case stripPrefix needle value of
        Just rest -> replacement ++ replaceAll needle replacement rest
        Nothing -> case value of
          [] -> []
          character : rest -> character : replaceAll needle replacement rest

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--list\" `isInfixOf` s" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts = []

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["--list"]) 
go "--list" _ = pure "--list expects no arguments"
go option _ = pure ("unknown buttons option: " ++ option)
