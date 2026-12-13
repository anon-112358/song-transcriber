module CreateOnlineDb where

import Codec.Archive.Zip (
    Archive (zEntries),
    Entry (eRelativePath),
    fromEntry,
    toArchiveOrFail,
 )
import Control.Monad (when)
import Data.ByteString.Builder (Builder, toLazyByteString)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBSC
import Data.Maybe (isNothing)
import System.Directory (getTemporaryDirectory, withCurrentDirectory)
import System.Directory qualified as Directory
import System.Environment (lookupEnv)
import System.FilePath (dropExtension, joinPath, takeFileName, (<.>), (</>))
import System.IO.Temp (createTempDirectory)
import System.Process (callProcess)

fileLimit :: Int
fileLimit = 1024 * 1024 * 24

-- todo: get file size limit from args
-- todo: check that user has all required tools (npm, npx) in their PATH beforehand
-- todo: use ram folder on linux
-- todo: check that every time I'm using or creating a folder, all folders above it are created too.

-- create temp folder

tempFolderPath :: IO FilePath
tempFolderPath = do
    tmp <- getTemporaryDirectory
    createTempDirectory tmp "temp-midi-server-install"

-- insert wrangler.jsonc

insertHeaders :: FilePath -> IO ()
insertHeaders path =
    Prelude.writeFile (joinPath [path, "wrangler.jsonc"]) "{\"name\": \"midi-server\",\"compatibility_date\": \"2026-12-09\",\"assets\": {\"directory\": \"./midi\",\"html_handling\": \"none\",\"not_found_handling\": \"none\"}}"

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

concatSongs :: [(FilePath, LBS.ByteString)] -> [[(FilePath, LBS.ByteString)]]
concatSongs = go 0 []
  where
    go _ l [] = [reverse l | not (null l)]
    go size l (file@(_, bs) : rest)
        | null l || size + len <= fromIntegral fileLimit = go (size + len) (file : l) rest
        | otherwise = reverse l : go 0 [] (file : rest)
      where
        len = LBS.length bs

-- insert /midi/<unzipped contents of file.7z arg>

insertFiles :: FilePath -> [[(FilePath, LBS.ByteString)]] -> IO ()
insertFiles path songs = mapM_ (uncurry LBS.writeFile) (makeAllFiles songs)
  where
    makeNewFile :: Builder -> [(FilePath, LBS.ByteString)] -> LBS.ByteString
    makeNewFile current files | null files = toLazyByteString current
    makeNewFile current (x : newFiles) = makeNewFile newBs newFiles
      where
        (p, bytes) = x
        -- 64 bit header (# of bytes of data), 128 byte song name (use LBS.takeWhile (/= 0) bs to decode), midi file data.
        newBs = B.int64LE (LBS.length bytes) <> B.lazyByteString (LBS.take 128 (LBSC.pack (takeFileName (dropExtension p)) <> LBS.repeat 0)) <> B.lazyByteString bytes <> current
    makeNewFile _ _ = error ""
    makeAllFiles :: [[(FilePath, LBS.ByteString)]] -> [(FilePath, LBS.ByteString)]
    makeAllFiles l = zipWith (\f i -> (path </> "midi" </> ("batch" ++ show i <.> "bin"), makeNewFile mempty f)) l [0 :: Int ..]

-- npm install -D wrangler into the folder

installWrangler :: IO ()
installWrangler = do
    path <- tempFolderPath
    withCurrentDirectory path $ do
        callProcess "npm" ["init", "-y", "--silent"]
        callProcess "npm" ["install", "-D", "--silent", "--no-audit", "--no-fund", "wrangler"]

-- npx wrangler login && deploy

loginAndDeploy :: IO ()
loginAndDeploy = do
    path <- tempFolderPath
    apiToken <- lookupEnv "CLOUDFLARE_API_TOKEN"
    withCurrentDirectory path $ do
        when (isNothing apiToken) $
            callProcess "npx" ["wrangler", "login"]
        callProcess "npx" ["--no-install", "wrangler", "deploy"]

-- print server URL

-- todo finish
finalPrint :: IO ()
finalPrint = print "Done!"

-- orchestration

execute :: FilePath -> IO ()
execute zipPath = do
    staging <- tempFolderPath
    insertHeaders staging
    Directory.createDirectoryIfMissing True (staging </> "midi")
    songData <- getSongs zipPath
    insertFiles staging (concatSongs songData)
    installWrangler
    loginAndDeploy
