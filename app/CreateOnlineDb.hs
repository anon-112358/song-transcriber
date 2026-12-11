module CreateOnlineDb where

import Codec.Archive.Zip (
    Archive (zEntries),
    Entry (eRelativePath),
    fromEntry,
    toArchiveOrFail,
 )
import Control.Monad (when)
import qualified Data.ByteString.Lazy as LBS (ByteString, length, readFile)
import Data.Maybe (isNothing)
import Distribution.Compat.Environment (lookupEnv)
import Distribution.Compat.Internal.TempFile (
    createTempDirectory,
 )
import System.Directory (getTemporaryDirectory, withCurrentDirectory)
import System.FilePath (joinPath)
import System.Process (callProcess)

fileLimit :: Int
fileLimit = 1024 * 1024 * 24

-- todo: get file size limit from args
-- todo: check that user has all required tools (npm, npx) in their PATH beforehand

-- create temp folder

tempFolderPath :: IO FilePath
tempFolderPath = do
    tmp <- getTemporaryDirectory
    createTempDirectory tmp "temp-midi-server-install"

-- insert wrangler.jsonc

insertHeaders :: IO ()
insertHeaders = do
    path <- tempFolderPath
    writeFile (joinPath [path, "wrangler.jsonc"]) "{\"name\": \"midi-server\",\"compatibility_date\": \"2026-12-09\",\"assets\": {\"directory\": \"./midi\",\"html_handling\": \"none\",\"not_found_handling\": \"none\"}}"

-- get unzipped files into memory

getSongs :: FilePath -> IO [(FilePath, LBS.ByteString)]
getSongs file = do
    raw <- LBS.readFile file
    case toArchiveOrFail raw of
        Left err -> fail ("Invalid zip: " ++ err)
        Right archive ->
            pure
                [ (eRelativePath e, fromEntry e)
                | e <- zEntries archive
                , not (null (eRelativePath e))
                , last (eRelativePath e) /= '/'
                ]

-- concat files together

concatSongs :: Int -> [(FilePath, LBS.ByteString)] -> [[(FilePath, LBS.ByteString)]]
concatSongs concatSongs = go 0 []
  where
    go _ l [] = [reverse l | not (null l)]
    go size l (file@(_, bs) : rest)
        | null l || size + len <= fromIntegral fileLimit = go (size + len) (file : l) rest
        | otherwise = reverse l : go 0 [] (file : rest)
      where
        len = LBS.length bs

-- insert /midi/<unzipped contents of file.7z arg>

insertFiles :: IO ()
insertFiles = do
    path <- tempFolderPath
    let
        makeNewFile :: Int -> LBS.ByteString -> [(FilePath, LBS.ByteString)] -> (FilePath, LBS.ByteString)
        makeNewFile current files i | null files = (joinPath [path, "midi", "batch" ++ show i ++ ".bin"], current)
        makeNewFile current (x : newFiles) i = makeNewFile newBs newFiles (i + 1)
          where
            (_, bytes) = x
            newBs = (show (length bytes) : bytes) : current
        makeNewFile _ _ _ = error ""

    return ()

-- npm install -D wrangler into the folder

installWrangler :: IO ()
installWrangler = do
    path <- tempFolderPath
    withCurrentDirectory path $ do
        callProcess "npm" ["init", "-y", "--silent"]
        callProcess "npm" ["install", "-D", "--silent", "--no-audit", "--no-fund", "wrangler"]

-- npx wrangler login
-- npx wrangler deploy

loginAndDeploy :: IO ()
loginAndDeploy = do
    path <- tempFolderPath
    apiToken <- lookupEnv "CLOUDFLARE_API_TOKEN"
    withCurrentDirectory path $ do
        when (isNothing apiToken) $
            callProcess "npx" ["wrangler", "login"]
        callProcess "npx" ["--no-install", "wrangler", "deploy"]

-- print server URL