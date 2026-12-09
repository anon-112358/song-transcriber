module CreateOnlineDb where

import Codec.Archive.Zip (
    Archive (zEntries),
    Entry (eRelativePath),
    fromEntry,
    toArchiveOrFail,
 )
import Data.ByteString.Lazy as LBS (ByteString, readFile)
import Distribution.Compat.Internal.TempFile (
    createTempDirectory,
 )
import System.Directory (getTemporaryDirectory, withCurrentDirectory)
import System.FilePath (joinPath)
import System.Process (callProcess)

-- check that user has all required tools (npm, npx) in their PATH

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

concatSongs :: [(FilePath, LBS.ByteString)] -> IO ()
concatSongs songs = go 0 songs
  where
    go idx l [] = (l, idx)
    go idx l (x : xs)
        | size > 20000 = (l, idx)
        | otherwise = go (idx + 1) xs
      where
        size = length $ l !! idx

-- insert /midi/<unzipped contents of file.7z arg>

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
    withCurrentDirectory path $ do
        callProcess "npx" ["wrangler", "login"]
        callProcess "npx" ["wrangler", "deploy"]

-- print server URL