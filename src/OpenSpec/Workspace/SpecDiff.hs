-- | Parsing and diffing OpenSpec specifications.
--
-- The original 'OpenSpecView.SpecDiff' module is used largely verbatim in
-- this library.  All identifiers have been renamed to avoid leaking the
-- original application names.  The public surface is minimal – just enough to
-- read a spec file, parse its contents into a `SpecDoc`, and compare two
-- specs.
module OpenSpec.Workspace.SpecDiff
  ( -- * Types
    SpecName
  , SpecRequirement(..)
  , SpecDoc(..)
  , SpecChange(..)
    -- * Parsing
  , parseSpecDoc
  , parseSpecFile
    -- * Diffing
  , diffDocs
  , diffPaths
    -- * Utility
  , specChangeType
  , specChangeReq
  , renderSpecDiff
  ) where

import Data.Char (toLower)
import Data.List (intercalate, find)
import System.Directory (doesFileExist)

-- | The name of a spec, extracted from the "# Spec: <name>" heading.
type SpecName = String

-- | A requirement in a spec file.
data SpecRequirement = SpecRequirement
  { reqId   :: String
  , reqTitle :: String
  , reqBody  :: String
  } deriving (Eq, Show)

-- | A spec document.
data SpecDoc = SpecDoc
  { docName :: SpecName
  , docRequirements :: [SpecRequirement]
  } deriving (Eq, Show)

-- | A change between two specs.
data SpecChange = Added   { addReq :: SpecRequirement }
                | Modified { beforeReq :: SpecRequirement
                          , afterReq  :: SpecRequirement }
                | Removed  { remReq :: SpecRequirement }
                deriving (Eq, Show)

trim :: String -> String
trim = unwords . words

-- | Whether the first string starts with the second.
startsWith :: String -> String -> Bool
startsWith p s = take (length p) s == p

normalize :: String -> String
normalize = unwords . map (map toLower) . words

-- | Title of a requirement heading.
reqHeadingTitle :: String -> Maybe String
reqHeadingTitle l =
  let t = trim l
      noHash = dropWhile (== '#') t
      rest = dropWhile (== ' ') noHash
  in if startsWith "Requirement:" rest
        then Just $ trim $ drop 12 $ dropWhile (== ' ') rest
        else Nothing

-- | Test if a line is any heading.
isHeading :: String -> Bool
isHeading s = case s of
  '#':_ -> True
  _ -> False

-- | Test if a line is a level 1 heading.
isLevel1Heading :: String -> Bool
isLevel1Heading s = case s of
  '#':xs -> firstChar xs /= Just '#'
  _ -> False

firstChar :: String -> Maybe Char
firstChar [] = Nothing
firstChar (c:_) = Just c

-- | Extract the name of the spec from a list of lines.
extractName :: [String] -> String
extractName ls =
  case find isLevel1Heading ls of
    Just l ->
      let t = trim $ drop 1 l
      in if startsWith "Spec:" t
           then trim $ drop 5 t
           else t
    Nothing -> ""

-- | Extract all requirements from the body of a spec.
extractRequirements :: [String] -> [SpecRequirement]
extractRequirements ls = numbered (go ls)
  where
    go [] = []
    go (l:rest) =
      case reqHeadingTitle l of
        Just title ->
          let (body, rest') = takeBody rest []
          in SpecRequirement "" title (trim $ concat body) : go rest'
        Nothing -> go rest
    numbered = zipWith (\i r -> r { reqId = "R" ++ show i }) ([1 ..] :: [Int])

-- | Accumulate a requirement body until the next heading.
takeBody :: [String] -> [String] -> ([String], [String])
takeBody (l:rest) acc
  | isHeading l = (reverse acc, l:rest)
  | otherwise = takeBody rest (l:acc)
takeBody [] acc = (reverse acc, [])

-- | Diff two specs and return a list of changes.
--
-- The diff compares the **titles** of requirements – if a title is
-- present in the delta spec but not in the main spec it is considered
-- "added"; if a title is missing from the delta spec it is
-- "removed"; otherwise the bodies are compared to determine whether the
-- requirement was modified.

diffDocs :: SpecDoc -> SpecDoc -> [SpecChange]
diffDocs delta main =
  let norm r = normalize $ reqTitle r
      mainNorm = [ (normalize $ reqTitle r, r) | r <- docRequirements main ]
      matchedTitles = map norm $ docRequirements delta
      deltaChanges = concatMap step (docRequirements delta)
      removed = [ Removed { remReq = r } | r <- docRequirements main, not (matchTitle r) ]
      step d = case lookup (norm d) mainNorm of
        Nothing -> [ Added { addReq = d } ]
        Just m | normalize (reqBody d) == normalize (reqBody m) -> []
               | otherwise -> [ Modified { beforeReq = m, afterReq = d } ]
      matchTitle r = any (== norm r) matchedTitles
  in deltaChanges ++ removed

specChangeType :: SpecChange -> String
specChangeType Added{} = "added"
specChangeType Modified{} = "modified"
specChangeType Removed{} = "removed"

specChangeReq :: SpecChange -> SpecRequirement
specChangeReq Added{addReq = r} = r
specChangeReq Modified{afterReq = r} = r
specChangeReq Removed{remReq = r} = r

-- | Parse a spec document from a `String`.
parseSpecDoc :: String -> SpecDoc
parseSpecDoc content = SpecDoc name reqs
  where
    ls = lines content
    name = extractName ls
    reqs = extractRequirements ls

-- | Parse a spec file from disk.
parseSpecFile :: FilePath -> IO (Either String SpecDoc)
parseSpecFile path = do
  exists <- doesFileExist path
  if not exists
    then return (Left $ "spec file not found: " ++ path)
    else do
      content <- readFile path
      return (Right $ parseSpecDoc content)

-- | Diff two spec files.
diffPaths :: FilePath -> FilePath -> IO (Either String [SpecChange])
diffPaths deltaPath mainPath = do
  mDelta <- parseSpecFile deltaPath
  case mDelta of
    Left e -> return (Left e)
    Right docDelta -> do
      mMain <- parseSpecFile mainPath
      case mMain of
        Left e -> return (Left e)
        Right docMain -> pure (Right (diffDocs docDelta docMain))

-- | Render a diff – a very small helper for command line tools.
renderSpecDiff :: String -> [SpecChange] -> String
renderSpecDiff name changes =
  header ++ "\n" ++ statusLine ++ "\n" ++ body
  where
    header = "Spec Diff: " ++ name
    nAdded = length [ () | Added{} <- changes ]
    nMod = length [ () | Modified{} <- changes ]
    nRem = length [ () | Removed{} <- changes ]
    statusLine = "Summary: " ++ show nAdded ++ " added, " ++ show nMod ++ " modified, " ++ show nRem ++ " removed"
    body = intercalate "\n\n" (map renderOne changes)
    renderOne c = case c of
      Added{addReq = r} -> "++ [added] " ++ reqTitle r ++ "\n    " ++ firstLine (reqBody r)
      Modified{afterReq = a} -> "~ [modified] " ++ reqTitle a ++ "\n    " ++ firstLine (reqBody a)
      Removed{remReq = r} -> "-- [removed] " ++ reqTitle r

firstLine :: String -> String
firstLine s = case break (== '\n') s of
  (l, _) -> l
