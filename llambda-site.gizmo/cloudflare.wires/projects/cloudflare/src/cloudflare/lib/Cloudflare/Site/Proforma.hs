module Cloudflare.Site.Proforma where

import Data.List
import Control.Monad
import System.Directory
import System.Environment
import System.FilePath
import qualified ReadWriteAndType as RW

data SiteProforma = SiteProforma
  { proformaTitle :: String
  , proformaPublicUrl :: String
  , proformaGhcupCommand :: String
  , proformaPages :: [Page]
  , proformaProducts :: [Product]
  }
  deriving (Eq, Show)

data Page = Page
  { pageSlug :: String
  , pageTitle :: String
  , pagePath :: String
  , pageKind :: String
  , pageNav :: String
  , pageSummary :: String
  , pageApi :: String
  , pageAgent :: String
  , pageAdapter :: String
  , pagePlaceholder :: String
  }
  deriving (Eq, Show)

data Product = Product
  { productName :: String
  , productSlug :: String
  , productStatus :: String
  , productSummary :: String
  , productImage :: String
  , productImageSource :: String
  , productInstallNote :: String
  , productInstallCommand :: String
  , productCommands :: [(String, String)]
  , productProvides :: [String]
  , productPackaging :: String
  }
  deriving (Eq, Show)

loadSiteProforma :: IO (Either String SiteProforma)
loadSiteProforma = do
  located <- locateSiteProforma
  case located of
    Nothing -> pure (Left "site.proforma not found; set LLAMBDA_SITE_PROFORMA or run from cloudflare.wires")
    Just path -> parseSiteProforma path <$> RW.readFileStrict path

locateSiteProforma :: IO (Maybe FilePath)
locateSiteProforma = do
  override <- lookupEnv "LLAMBDA_SITE_PROFORMA"
  case override of
    Just path | not (null (trim path)) -> do
      let clean = trim path
      exists <- doesFileExist clean
      pure (if exists then Just clean else Nothing)
    _ -> do
      cwd <- getCurrentDirectory
      let candidates = take 8 $ iterate takeDirectory cwd
      firstExisting [dir </> "site.proforma" | dir <- candidates]

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (path : rest) = do
  exists <- doesFileExist path
  if exists then pure (Just path) else firstExisting rest

parseSiteProforma :: FilePath -> String -> Either String SiteProforma
parseSiteProforma path text = do
  ParsedProforma siteFields pageBuilders productBuilders <- parseSiteProformaBuilders path text
  title <- requireField path "site title" "title" siteFields
  publicUrl <- requireField path "site public-url" "public-url" siteFields
  ghcup <- requireField path "site ghcup" "ghcup" siteFields
  pages <- buildPages path pageBuilders
  products <- buildProducts path productBuilders
  let proforma = SiteProforma title publicUrl ghcup pages products
  validateSiteProforma path proforma
  pure proforma

data Entry = Entry
  { entryLine :: Int
  , entryText :: String
  }
  deriving (Eq, Show)

parseLine :: (Int, String) -> Entry
parseLine (lineNumber, raw) =
  Entry lineNumber (trim (stripComment raw))

stripComment :: String -> String
stripComment = takeWhile (/= '#')

data ActiveSection
  = ActiveSite
  | ActivePage
  | ActiveProduct
  deriving (Eq, Show)

data ParseState = ParseState
  { stateSiteFields :: [(String, String)]
  , statePages :: [PageBuilder]
  , stateProducts :: [ProductBuilder]
  , stateActive :: ActiveSection
  }
  deriving (Eq, Show)

data ParsedProforma = ParsedProforma [(String, String)] [PageBuilder] [ProductBuilder]
  deriving (Eq, Show)

emptyParseState :: ParseState
emptyParseState = ParseState [] [] [] ActiveSite

finishParseState :: ParseState -> ParsedProforma
finishParseState state =
  ParsedProforma (stateSiteFields state) (statePages state) (stateProducts state)

parseEntry :: ParseState -> Entry -> Either String ParseState
parseEntry state entry =
  case words (entryText entry) of
    ["site", _] -> Right state {stateActive = ActiveSite}
    ["page", slug] -> Right state {statePages = emptyPage slug : statePages state, stateActive = ActivePage}
    ["product", slug] -> Right state {stateProducts = emptyProduct slug : stateProducts state, stateActive = ActiveProduct}
    _ ->
      case break (== ':') (entryText entry) of
        (key, ':' : value) ->
          case stateActive state of
            ActiveSite ->
              Right state {stateSiteFields = (trim key, trim value) : stateSiteFields state}
            ActivePage ->
              case statePages state of
                [] -> Left ("page field before page declaration at line " ++ show (entryLine entry))
                pageBuilder : rest -> do
                  pageBuilder' <- addPageField entry (trim key) (trim value) pageBuilder
                  Right state {statePages = pageBuilder' : rest}
            ActiveProduct ->
              case stateProducts state of
                [] -> Left ("product field before product declaration at line " ++ show (entryLine entry))
                productBuilder : rest -> do
                  productBuilder' <- addProductField entry (trim key) (trim value) productBuilder
                  Right state {stateProducts = productBuilder' : rest}
        _ -> Left ("invalid proforma line " ++ show (entryLine entry) ++ ": " ++ entryText entry)

data PageBuilder = PageBuilder
  { pageBuilderSlug :: String
  , pageBuilderFields :: [(String, String)]
  }
  deriving (Eq, Show)

emptyPage :: String -> PageBuilder
emptyPage slug = PageBuilder slug []

addPageField :: Entry -> String -> String -> PageBuilder -> Either String PageBuilder
addPageField entry key value pageBuilder
  | key `elem` pageFieldNames =
      Right pageBuilder {pageBuilderFields = (key, value) : pageBuilderFields pageBuilder}
  | otherwise =
      Left ("unknown page field at line " ++ show (entryLine entry) ++ ": " ++ key)

pageFieldNames :: [String]
pageFieldNames =
  ["title", "path", "kind", "nav", "summary", "api", "agent", "adapter", "placeholder"]

data ProductBuilder = ProductBuilder
  { builderSlug :: String
  , builderFields :: [(String, String)]
  , builderCommands :: [(String, String)]
  , builderProvides :: [String]
  }
  deriving (Eq, Show)

emptyProduct :: String -> ProductBuilder
emptyProduct slug = ProductBuilder slug [] [] []

addProductField :: Entry -> String -> String -> ProductBuilder -> Either String ProductBuilder
addProductField entry key value productBuilder
  | "command " `isPrefixOf` key =
      let label = trim (drop (length "command ") key)
       in if null label
            then Left ("empty command label at line " ++ show (entryLine entry))
            else Right productBuilder {builderCommands = builderCommands productBuilder ++ [(label, value)]}
  | key == "provides" =
      Right productBuilder {builderProvides = builderProvides productBuilder ++ [value]}
  | key `elem` productFieldNames =
      Right productBuilder {builderFields = (key, value) : builderFields productBuilder}
  | otherwise =
      Left ("unknown product field at line " ++ show (entryLine entry) ++ ": " ++ key)

productFieldNames :: [String]
productFieldNames =
  ["name", "status", "summary", "image", "asset", "install-note", "install", "packaging"]

validateSiteProforma :: FilePath -> SiteProforma -> Either String ()
validateSiteProforma path proforma = do
  let products = proformaProducts proforma
      slugs = map productSlug products
      images = map productImage products
      pages = proformaPages proforma
      pageSlugs = map pageSlug pages
      pagePaths = map pagePath pages
  requireUnique path "product slug" slugs
  requireUnique path "product image" images
  requireUnique path "page slug" pageSlugs
  requireUnique path "page path" pagePaths
  mapM_ (requirePageKind path) pages
  if null products
    then Left (path ++ ": expected at least one product")
    else Right ()

requirePageKind :: FilePath -> Page -> Either String ()
requirePageKind path sitePage =
  if pageKind sitePage `elem` acceptedPageKinds
    then Right ()
    else Left (path ++ ": unknown page kind for page " ++ pageSlug sitePage ++ ": " ++ pageKind sitePage)

acceptedPageKinds :: [String]
acceptedPageKinds =
  ["chat-pane"]

finalizePage :: FilePath -> PageBuilder -> Either String Page
finalizePage path builder = do
  title <- requirePageField path (pageBuilderSlug builder) "title" builder
  targetPath <- requirePageField path (pageBuilderSlug builder) "path" builder
  kind <- requirePageField path (pageBuilderSlug builder) "kind" builder
  nav <- requirePageField path (pageBuilderSlug builder) "nav" builder
  summary <- requirePageField path (pageBuilderSlug builder) "summary" builder
  api <- requirePageField path (pageBuilderSlug builder) "api" builder
  agent <- requirePageField path (pageBuilderSlug builder) "agent" builder
  adapter <- requirePageField path (pageBuilderSlug builder) "adapter" builder
  placeholder <- requirePageField path (pageBuilderSlug builder) "placeholder" builder
  pure
    Page
      { pageSlug = pageBuilderSlug builder
      , pageTitle = title
      , pagePath = targetPath
      , pageKind = kind
      , pageNav = nav
      , pageSummary = summary
      , pageApi = api
      , pageAgent = agent
      , pageAdapter = adapter
      , pagePlaceholder = placeholder
      }

requirePageField :: FilePath -> String -> String -> PageBuilder -> Either String String
requirePageField path slug key builder =
  requireField path ("page " ++ slug) key (pageBuilderFields builder)

finalizeProduct :: FilePath -> ProductBuilder -> Either String Product
finalizeProduct path builder = do
  name <- requireProductField path (builderSlug builder) "name" builder
  status <- requireProductField path (builderSlug builder) "status" builder
  summary <- requireProductField path (builderSlug builder) "summary" builder
  image <- requireProductField path (builderSlug builder) "image" builder
  asset <- requireProductField path (builderSlug builder) "asset" builder
  note <- requireProductField path (builderSlug builder) "install-note" builder
  install <- requireProductField path (builderSlug builder) "install" builder
  packaging <- requireProductField path (builderSlug builder) "packaging" builder
  pure
    Product
      { productName = name
      , productSlug = builderSlug builder
      , productStatus = status
      , productSummary = summary
      , productImage = image
      , productImageSource = asset
      , productInstallNote = note
      , productInstallCommand = install
      , productCommands = builderCommands builder
      , productProvides = builderProvides builder
      , productPackaging = packaging
      }

requireProductField :: FilePath -> String -> String -> ProductBuilder -> Either String String
requireProductField path slug key builder =
  requireField path ("product " ++ slug) key (builderFields builder)

requireField :: FilePath -> String -> String -> [(String, String)] -> Either String String
requireField path scope key fields =
  case lookup key fields of
    Just value | not (null value) -> Right value
    _ -> Left (path ++ ": missing " ++ key ++ " in " ++ scope)

requireUnique :: FilePath -> String -> [String] -> Either String ()
requireUnique path label values =
  case values \\ nub values of
    [] -> Right ()
    duplicate : _ -> Left (path ++ ": duplicate " ++ label ++ ": " ++ duplicate)

buildPages :: FilePath -> [PageBuilder] -> Either String [Page]
buildPages path builders = mapM (finalizePage path) (reverse builders)

buildProducts :: FilePath -> [ProductBuilder] -> Either String [Product]
buildProducts path builders = mapM (finalizeProduct path) (reverse builders)

parseSiteProformaBuilders :: FilePath -> String -> Either String ParsedProforma
parseSiteProformaBuilders _path text =
  finishParseState <$> foldM parseEntry emptyParseState (filter (not . null . entryText) (map parseLine (zip [1 :: Int ..] (lines text))))

trim :: String -> String
trim = reverse . dropWhile isSpaceChar . reverse . dropWhile isSpaceChar

isSpaceChar :: Char -> Bool
isSpaceChar c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
