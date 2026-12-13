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
import Data.Time (DayOfMonth, MonthOfYear, TimeOfDay (todHour, todMin), UTCTime (utctDayTime), Year, timeToTimeOfDay, toGregorian)
import Data.Time.Clock (getCurrentTime, utctDay)
import Embeds (indexHtmlA, indexHtmlB, indexHtmlElement, wranglerConfig)
import GHC.Base (join)
import GHC.IO.Handle (hSetBuffering)
import System.Directory (getTemporaryDirectory, withCurrentDirectory)
import System.Directory qualified as Directory
import System.Environment (lookupEnv)
import System.FilePath (dropExtension, joinPath, takeFileName, (<.>), (</>))
import System.IO (BufferMode (..), stdout)
import System.IO.Temp (withTempDirectory)
import System.Process (callProcess)
import Text.Printf (printf)

fileLimit :: Int
fileLimit = 1024 * 1024 * 20 -- 5 MiB of headroom

-- todo: get file size limit from args
-- todo: check that user has all required tools (npm, npx) in their PATH beforehand
-- todo: use ram folder on linux
-- todo: check that every time I'm using or creating a folder, all folders above it are created too.

-- insert wrangler.jsonc and ensure /midi/ is created

setupFolder :: FilePath -> IO ()
setupFolder path = do
    Prelude.writeFile (joinPath [path, "wrangler.jsonc"]) wranglerConfig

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

getGroupedFiles :: FilePath -> [[(FilePath, LBS.ByteString)]] -> [(FilePath, LBS.ByteString)]
getGroupedFiles path = makeAllFiles
  where
    makeNewFile :: Builder -> [(FilePath, LBS.ByteString)] -> Builder -> LBS.ByteString
    makeNewFile result toDo songNames | null toDo = toLazyByteString (songNames <> result)
    makeNewFile totalPayload (x : newFiles) totalNames = makeNewFile newBs newFiles newName
      where
        (p, bytes) = x
        -- 64 bit header (# of bytes of data), 128 byte song name (use LBS.takeWhile (/= 0) bs to decode), midi file data.
        newBs = numBytes <> fileName <> newPayload <> totalPayload

        numBytes = B.int64LE (LBS.length bytes)
        slashB = B.lazyByteString (LBSC.pack "/")
        newName = fileName <> slashB <> totalNames
        fileName = B.lazyByteString (LBS.take 128 (LBSC.pack (takeFileName (dropExtension p)) <> LBS.repeat 0))
        newPayload = B.lazyByteString bytes
    makeNewFile _ _ _ = error ""
    makeAllFiles :: [[(FilePath, LBS.ByteString)]] -> [(FilePath, LBS.ByteString)]
    makeAllFiles l = zipWith (\f i -> (path </> "midi" </> ("batch" ++ show i <.> "bin"), makeNewFile mempty f mempty)) l [0 :: Int ..]

-- insert /midi/<unzipped contents of file.7z arg>

writeFiles :: [(FilePath, LBSC.ByteString)] -> IO ()
writeFiles = mapM_ (uncurry LBS.writeFile)

-- insert index.html

makeIndex :: FilePath -> [(FilePath, Int)] -> IO ()
makeIndex path songs = Prelude.writeFile (joinPath [path, "index.html"]) . content =<< getCurrentTime
  where
    content t = indexHtmlA ++ elements t ++ indexHtmlB
    elements t = join $ map (\(p, s) -> indexHtmlElement (takeFileName p) (date t) (show s)) songs
    date t = major (toGregorian (utctDay t)) ++ " " ++ minor (timeToTimeOfDay (utctDayTime t))
    minor :: TimeOfDay -> String
    minor t = printf "%02d:%02d" (todHour t) (todMin t)
    major :: (Year, MonthOfYear, DayOfMonth) -> String
    major (y, m, d) = printf "%02d-%02d-%04d" d m y

-- npm install -D wrangler into the folder

installWrangler :: FilePath -> IO ()
installWrangler path = do
    withCurrentDirectory path $ do
        callProcess "npm" ["init", "-y", "--silent"]
    withCurrentDirectory path $ do
        callProcess "npm" ["install", "-D", "--silent", "--no-audit", "--no-fund", "wrangler"]

-- npx wrangler login && deploy

loginAndDeploy :: FilePath -> IO ()
loginAndDeploy path = do
    apiToken <- lookupEnv "CLOUDFLARE_API_TOKEN"
    withCurrentDirectory path $ do
        when (isNothing apiToken) $
            callProcess "npx" ["wrangler", "login"]
        callProcess "npx" ["wrangler", "deploy"]

-- print server URL

-- todo finish
finalPrint :: IO ()
finalPrint = putStrLn "Done!"

-- orchestration

uploadServer :: FilePath -> IO ()
uploadServer zipPath = do
    tmp <- getTemporaryDirectory
    System.IO.Temp.withTempDirectory tmp "wrangler-midi-server-staging" $ \staging -> do
        Directory.createDirectoryIfMissing True (staging </> "midi")
        hSetBuffering System.IO.stdout LineBuffering
        putStrLn ("Temporary directory being used for staging server: " ++ staging)
        setupFolder staging
        putStrLn "Extracting songs..."
        songData <- getSongs zipPath
        putStrLn ("Inserting songs at " ++ (staging </> "midi") ++ "...")
        let groupedFiles = getGroupedFiles staging (concatSongs songData)
        writeFiles groupedFiles
        makeIndex (staging </> "midi") (map (\(p, b) -> (p, fromIntegral (LBS.length b))) groupedFiles)
        putStrLn "Temporarily installing wrangler..."
        installWrangler staging
        putStrLn "Deploying server..."
        loginAndDeploy staging
        finalPrint
