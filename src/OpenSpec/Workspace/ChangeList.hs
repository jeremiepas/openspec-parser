-- | Parsing and analysis of the *changes* directory of an OpenSpec workspace.
--
-- The functions in this module let you enumerate changes, read their
-- `tasks.md` files, and determine how many tasks are completed, missing, etc.
--
-- The functions are pure where possible, and side‑effects are isolated to
-- the IO actions required to read the filesystem.
module OpenSpec.Workspace.ChangeList
  ( -- * Types
    ChangeName
  , TaskStatus
  , TaskCount
  , ChangeInfo(..)
    -- * Parsing tasks.md
  , parseTasksMd
  , computeStatus
    -- * Filesystem helpers
  , readChangeInfo
  , readAllChangeInfos
    -- * Convenience
  , combine'
  , takeBaseName
  ) where

import Control.Monad (forM, filterM)
import Data.List (sortBy)
import qualified Data.List as List
import Data.Maybe (catMaybes)
import Data.Time (defaultTimeLocale, formatTime, UTCTime(..), diffUTCTime, fromGregorian)
import Data.Ord (comparing, Down(..))
import System.Directory (doesDirectoryExist, doesFileExist, getModificationTime,
                        listDirectory)

-- | A change directory name.
--
-- The workspace keeps a directory per change.  The name is used as the
-- identifier in the public API.
type ChangeName = String

-- | Human‑readable status for the number of completed tasks.
type TaskStatus = String

-- | Number of tasks.
type TaskCount = Int

-- | Metadata extracted from a change directory.
--
-- The values correspond to what the original tools exposed.  They can be used
-- for reporting in a dashboard.
data ChangeInfo = ChangeInfo
  { changeName         :: ChangeName
  , changeStatus       :: TaskStatus
  , changeCompleted    :: TaskCount
  , changeTotal        :: TaskCount
  , changeLastModified :: Maybe String
  } deriving (Eq, Show)

-- | Classify a line that could be a task checkbox.
--
-- Returns `Just True` when the line starts with `- [x]` or `- [X]`,
-- `Just False` for `- [ ]`, and `Nothing` otherwise.
classifyTask :: String -> Maybe Bool
classifyTask s = case dropWhile (== ' ') s of
  '-':rest ->
    let rest' = dropWhile (== ' ') rest
    in case rest' of
      '[':c:']':_ -> Just (c == 'x' || c == 'X')
      _ -> Nothing
  _ -> Nothing

-- | Count completed and total tasks inside a `tasks.md` file.
parseTaskCounts :: String -> (TaskCount, TaskCount)
parseTaskCounts = List.foldl' step (0, 0) . lines
  where
    step (done, total) line =
      case classifyTask line of
        Just True  -> (done + 1, total + 1)
        Just False -> (done, total + 1)
        Nothing    -> (done, total)

-- | Determine the textual status for a pair of `done`/`total` counts.
computeStatus :: TaskCount -> TaskCount -> TaskStatus
computeStatus done total
  | total == 0    = "no-tasks"
  | done == total = "complete"
  | otherwise      = "in-progress"

-- | Parse the contents of a tasks.md file and return a `ChangeInfo`.
parseTasksMd :: ChangeName -> String -> ChangeInfo
parseTasksMd name content =
  let (done, total) = parseTaskCounts content
  in ChangeInfo
       { changeName = name
       , changeStatus = computeStatus done total
       , changeCompleted = done
       , changeTotal = total
       , changeLastModified = Nothing
       }

-- | Join two path fragments without relying on @filepath@.
combine' :: FilePath -> FilePath -> FilePath
combine' a b
  | not (null a) && last a == '/' = a ++ b
  | null a = b
  | otherwise = a ++ "/" ++ b

-- | Base name of a path (the last component).
--
-- Avoids a dependency on `filepath`.
takeBaseName :: FilePath -> FilePath
takeBaseName fp = reverse (takeWhile (/= '/') (reverse fp))

-- | Encode an mtime the way the original tool reports the UTC timestamp.
formatModTime :: UTCTime -> IO String
formatModTime t = do
  let msTotal = round (diffUTCTime t epoch * 1000) :: Integer
  pure (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" t
        ++ "." ++ pad3 (msTotal `mod` 1000) ++ "Z")

-- | Unix epoch used as a reference for relative timestamps.
--
-- The original implementation included this helper.
epoch :: UTCTime
epoch = UTCTime { utctDay = fromGregorian 1970 1 1, utctDayTime = 0 }

pad3 :: Integer -> String
pad3 n = take 3 (show n ++ "000")

-- | Recursively collect regular files under a directory.
listFilesRecursively :: FilePath -> IO [FilePath]
listFilesRecursively path = do
  entries <- listDirectory path
  results <- forM entries $ \e -> do
    let p = combine' path e
    isDir <- doesDirectoryExist p
    if isDir then listFilesRecursively p else return [p]
  return (concat results)

-- | Max mtime in a change directory.
maxMtime :: FilePath -> IO (Maybe UTCTime)
maxMtime changeDir = do
  files <- listFilesRecursively changeDir
  if null files
    then return Nothing
    else do
      mtimes <- forM files $ \f -> fmap Just (getModificationTime f)
      pure (Just (maximum (catMaybes mtimes)))

-- | Read the `tasks.md` for a change directory and produce a `ChangeInfo`.
readChangeInfo :: FilePath -> IO (Maybe ChangeInfo)
readChangeInfo changeDir = do
  let tasksPath = combine' changeDir "tasks.md"
  hasTasks <- doesFileExist tasksPath
  content <- if hasTasks then readFile tasksPath else return ""
  mtime <- maxMtime changeDir
  let info0 = parseTasksMd (takeBaseName changeDir) content
  mtimeStr <- case mtime of
    Just t -> fmap Just (formatModTime t)
    Nothing -> pure Nothing
  pure (Just (info0 { changeLastModified = mtimeStr }))

-- | Read all change directories directly under a folder.
readAllChangeInfos :: FilePath -> IO [ChangeInfo]
readAllChangeInfos changesRoot = do
  entries <- listDirectory changesRoot
  dirs <- filterM (\e -> do
                     isDir <- doesDirectoryExist (combine' changesRoot e)
                     pure (isDir && e /= "archive")) entries
  ordered <- forM dirs (readChangeInfo . combine' changesRoot)
  let allInfos = catMaybes ordered
  -- Sort by lastModified descending, breaking ties by name
  pure (sortBy (comparing (fmap Down changeLastModified) <> comparing changeName) allInfos)
