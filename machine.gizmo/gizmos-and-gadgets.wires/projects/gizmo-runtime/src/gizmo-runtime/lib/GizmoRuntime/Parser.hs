module GizmoRuntime.Parser where

import Data.Char
import Data.List
import qualified Data.Map.Strict as M
import GizmoRuntime.Model
import System.FilePath

data Acc = Acc
  { accName :: Maybe GizmoName,
    accImports :: M.Map String FilePath,
    accGadgets :: M.Map GadgetName Gadget,
    accJunctions :: [Junction],
    accBootstrap :: [GadgetName]
  }

parseGizmoFile :: FilePath -> IO (Either String Gizmo)
parseGizmoFile file = parseGizmoText file <$> readFile file

parseGizmoText :: FilePath -> String -> Either String Gizmo
parseGizmoText file input = do
  acc <- foldl step (Right (Acc Nothing M.empty M.empty [] [])) numbered
  name <- maybe (Left "missing gizmo: <name> line") Right (accName acc)
  let root = normalise (takeRoot file)
  pure
    ( Gizmo
        name
        file
        root
        (accImports acc)
        (accGadgets acc)
        (reverse (accJunctions acc))
        (reverse (accBootstrap acc))
    )
  where
    numbered = zip [1 :: Int ..] (lines input)
    step e line = e >>= parseLine file line

parseLine :: FilePath -> (Int, String) -> Acc -> Either String Acc
parseLine file (n, raw) acc = case words (takeBeforeComment raw) of
  [] -> Right acc
  ("gizmo" : name : []) -> addGizmoName n name acc
  ("use-gizmo" : alias : fields) -> addImport file n alias fields acc
  ("gadget" : name : fields) -> addGadget file n name fields acc
  ("expose-lib" : gadget : pkg : fields) -> addExposeLib file n gadget pkg fields acc
  ("expose-bin" : gadget : exe : fields) -> addExposeBin file n gadget exe fields acc
  ("junction" : consumer : provider : fields) -> addJunction n consumer provider fields acc
  ("bootstrap" : name : []) -> addBootstrap n name acc
  xs -> Left (at n ("unknown .gizmo directive: " ++ unwords xs))

takeBeforeComment :: String -> String
takeBeforeComment = takeWhile (/= '#')

addGizmoName :: Int -> String -> Acc -> Either String Acc
addGizmoName n name acc = case accName acc of
  Nothing -> do
    validateLocalName n "gizmo" name
    Right acc {accName = Just (GizmoName name)}
  Just existing -> Left (at n ("duplicate gizmo declaration: " ++ unGizmoName existing))

-- | @bootstrap \<gadget\>@ -- this gadget is established by the collection
-- installer before it sweeps the remaining gadgets.
addBootstrap :: Int -> String -> Acc -> Either String Acc
addBootstrap n name acc = do
  validateLocalName n "bootstrap" name
  let gadget = GadgetName name
  if gadget `elem` accBootstrap acc
    then Left (at n ("duplicate bootstrap declaration: " ++ name))
    else Right acc {accBootstrap = gadget : accBootstrap acc}

addGadget :: FilePath -> Int -> String -> [String] -> Acc -> Either String Acc
addGadget file n name fields acc = do
  validateLocalName n "gadget" name
  validateFields n ["root", "cabal"] fields
  root <- required n "root" fields
  cabal <- required n "cabal" fields
  let key = GadgetName name
  if M.member key (accGadgets acc)
    then Left (at n ("duplicate gadget declaration: " ++ name))
    else do
      let g = Gadget key (normRel file root) (normRel file cabal) [] []
      pure acc {accGadgets = M.insert key g (accGadgets acc)}

addImport :: FilePath -> Int -> String -> [String] -> Acc -> Either String Acc
addImport file n alias fields acc = do
  validateLocalName n "use-gizmo alias" alias
  validateFields n ["path"] fields
  path <- required n "path" fields
  if M.member alias (accImports acc)
    then Left (at n ("duplicate use-gizmo alias: " ++ alias))
    else pure acc {accImports = M.insert alias (normRel file path) (accImports acc)}

addExposeLib :: FilePath -> Int -> String -> String -> [String] -> Acc -> Either String Acc
addExposeLib file n gadget pkg fields acc = do
  validateLocalName n "gadget" gadget
  validateLocalName n "package" pkg
  validateFields n ["path"] fields
  path <- required n "path" fields
  let resolvedPath = normRel file path
      key = GadgetName gadget
  g <- lookupDeclaredGadget n key acc
  if isInside (gadgetRoot g) resolvedPath
    then do
      let packageName = PackageName pkg
      if any ((== packageName) . exposedPackageName) (gadgetExposedPackages g)
        then Left (at n ("duplicate exposed package for gadget " ++ gadget ++ ": " ++ pkg))
        else
          let ep = ExposedPackage packageName resolvedPath
           in Right acc {accGadgets = M.insert key (g {gadgetExposedPackages = gadgetExposedPackages g ++ [ep]}) (accGadgets acc)}
    else Left (at n ("exposed package path is outside gadget root: " ++ resolvedPath))

addExposeBin :: FilePath -> Int -> String -> String -> [String] -> Acc -> Either String Acc
addExposeBin file n gadget exe fields acc = do
  validateLocalName n "gadget" gadget
  validateLocalName n "program" exe
  validateFields n ["path"] fields
  path <- required n "path" fields
  let resolvedPath = normRel file path
      key = GadgetName gadget
  g <- lookupDeclaredGadget n key acc
  if isInside (gadgetRoot g) resolvedPath
    then do
      let exeName = ExeName exe
      if any ((== exeName) . exposedBinName) (gadgetExposedBins g)
        then Left (at n ("duplicate exposed program for gadget " ++ gadget ++ ": " ++ exe))
        else
          let eb = ExposedBin exeName resolvedPath
           in Right acc {accGadgets = M.insert key (g {gadgetExposedBins = gadgetExposedBins g ++ [eb]}) (accGadgets acc)}
    else Left (at n ("exposed bin path is outside gadget root: " ++ resolvedPath))

addJunction :: Int -> String -> String -> [String] -> Acc -> Either String Acc
addJunction n consumer provider fields acc = do
  validateLocalName n "junction consumer" consumer
  validateProviderName n provider
  validateFields n ["libs", "bins"] fields
  libs <- optionalList n "libs" fields
  bins <- optionalList n "bins" fields
  mapM_ (validateLocalName n "junction package") libs
  mapM_ (validateLocalName n "junction program") bins
  let j = Junction (GadgetName consumer) (GadgetName provider) (map PackageName libs) (map ExeName bins)
  Right acc {accJunctions = j : accJunctions acc}

pureUpdateGadget :: Int -> GadgetName -> (Gadget -> Gadget) -> Acc -> Either String Acc
pureUpdateGadget n name f acc = case M.lookup name (accGadgets acc) of
  Nothing -> Left (at n ("unknown gadget before declaration: " ++ unGadgetName name))
  Just g -> Right acc {accGadgets = M.insert name (f g) (accGadgets acc)}

lookupDeclaredGadget :: Int -> GadgetName -> Acc -> Either String Gadget
lookupDeclaredGadget n name acc = case M.lookup name (accGadgets acc) of
  Nothing -> Left (at n ("unknown gadget before declaration: " ++ unGadgetName name))
  Just g -> Right g

required :: Int -> String -> [String] -> Either String String
required n key fields = case field key fields of
  Just x -> Right x
  Nothing -> Left (at n ("missing " ++ key ++ "=<value>"))

validateFields :: Int -> [String] -> [String] -> Either String ()
validateFields n allowed fields = go [] fields
  where
    go _ [] = Right ()
    go seen (f : rest) = do
      key <- fieldKey n f
      if key `elem` allowed
        then
          if key `elem` seen
            then Left (at n ("duplicate field: " ++ key))
            else go (key : seen) rest
        else Left (at n ("unknown field: " ++ key))

fieldKey :: Int -> String -> Either String String
fieldKey n raw =
  case break (== '=') raw of
    (key, '=' : _) | not (null key) -> Right key
    _ -> Left (at n ("malformed field, expected key=value: " ++ raw))

validateLocalName :: Int -> String -> String -> Either String ()
validateLocalName n kind name =
  if not (null name) && all isNameChar name
    then Right ()
    else Left (at n ("invalid " ++ kind ++ " name: " ++ name))

validateProviderName :: Int -> String -> Either String ()
validateProviderName n name =
  case splitBy ':' name of
    [local] -> validateLocalName n "junction provider" local
    [alias, local] -> do
      validateLocalName n "junction provider alias" alias
      validateLocalName n "junction provider gadget" local
    _ -> Left (at n ("invalid junction provider name: " ++ name))

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c `elem` ['-', '_', '.']

optionalList :: Int -> String -> [String] -> Either String [String]
optionalList n key fields = case field key fields of
  Nothing -> Right []
  Just xs -> case splitCommas xs of
    Left e -> Left (at n e)
    Right parsed -> Right parsed

field :: String -> [String] -> Maybe String
field key = go
  where
    prefix = key ++ "="
    go [] = Nothing
    go (x : xs) = stripPrefix prefix x <|> go xs

splitCommas :: String -> Either String [String]
splitCommas xs = rejectDuplicates [] (filter (not . null) (map trim (splitBy ',' xs)))

rejectDuplicates :: [String] -> [String] -> Either String [String]
rejectDuplicates _ [] = Right []
rejectDuplicates seen (x : xs)
  | x `elem` seen = Left ("duplicate list entry: " ++ x)
  | otherwise = (x :) <$> rejectDuplicates (x : seen) xs

splitBy :: Char -> String -> [String]
splitBy _ [] = [""]
splitBy c xs = let (a, b) = break (== c) xs in a : case b of
  [] -> []
  (_ : rest) -> splitBy c rest

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

normRel :: FilePath -> FilePath -> FilePath
normRel file p
  | isAbsoluteish p = normalise p
  | otherwise = normalise (takeRoot file </> p)

at :: Int -> String -> String
at n msg = "line " ++ show n ++ ": " ++ msg

isInside :: FilePath -> FilePath -> Bool
isInside root path =
  let r = normalise root
      p = normalise path
   in p == r || (r ++ "\\") `prefixOf` p || (r ++ "/") `prefixOf` p

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x : xs) (y : ys) = x == y && prefixOf xs ys

renderParseError :: String -> String
renderParseError e = "gizmo parse error: " ++ e

(<|>) :: Maybe a -> Maybe a -> Maybe a
Just x <|> _ = Just x
Nothing <|> y = y
