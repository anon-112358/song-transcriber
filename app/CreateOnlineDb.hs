module CreateOnlineDb where

import Codec.Archive.Zip (forEntries, getEntry, unEntrySelector, withArchive)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.ByteString.Builder (Builder, toLazyByteString)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBSC
import Data.Functor ((<&>))
import Data.IORef (modifyIORef', newIORef)
import Data.List (intercalate, isInfixOf)
import Data.Maybe (isNothing)
import Data.Time (DayOfMonth, MonthOfYear, TimeOfDay (todHour, todMin), UTCTime (utctDayTime), Year, timeToTimeOfDay, toGregorian)
import Data.Time.Clock (getCurrentTime, utctDay)
import Embeds (indexHtmlA, indexHtmlB, indexHtmlElement, wranglerConfig)
import GHC.Base (join)
import GHC.IORef (readIORef)
import GHC.OldList (sortBy)
import System.Directory (withCurrentDirectory)
import System.Directory qualified as Directory
import System.Environment (lookupEnv)
import System.FilePath (dropExtension, joinPath, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (std_out), StdStream (CreatePipe), callProcess, createProcess, proc, readProcess)
import Text.Printf (printf)

fileLimit :: Int
fileLimit = 1024 * 1024 * 20 -- 5 MiB of headroom

-- todo: get file size limit from args
-- todo: check that user has all required tools (npm, npx) in their PATH beforehand
-- todo: use ram folder on linux if free_ram > archive * 2
-- todo: check that every time I'm using or creating a folder, all folders above it are created too.
-- todo: make the process use 1 file at a time rather than an array, then use forEntries properly

-- utils

getFileSizeFromPaths :: FilePath -> [FilePath] -> IO [(FilePath, Int)]
getFileSizeFromPaths = do go mempty
 where
  go :: IO [(FilePath, Int)] -> FilePath -> [FilePath] -> IO [(FilePath, Int)]
  go acc _ [] = acc
  go acc root ps = (\fs -> go (((head ps, fromIntegral fs) :) <$> acc) root (tail ps)) =<< Directory.getFileSize (root </> head ps)

-- insert wrangler.jsonc and ensure /midi/ is created

setupFolder :: FilePath -> IO ()
setupFolder path = do
  Prelude.writeFile (joinPath [path, "wrangler.jsonc"]) wranglerConfig

-- get unzipped files into memory

getSongs :: FilePath -> IO [(FilePath, LBS.ByteString)]
getSongs p = withArchive p $ do
  accRef <- liftIO (newIORef [])

  forEntries $ \sel -> do
    ebs <- getEntry sel
    let name = unEntrySelector sel
    liftIO (modifyIORef' accRef (\acc -> (name, LBS.fromStrict ebs) : acc))

  liftIO (readIORef accRef)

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

-- group files in memory

createGroupedFiles :: FilePath -> [[(FilePath, LBS.ByteString)]] -> [(FilePath, LBS.ByteString, [String])]
createGroupedFiles path = makeAllFiles
 where
  makeNewFile :: Builder -> [(FilePath, LBS.ByteString)] -> Builder -> [String] -> (LBS.ByteString, [String])
  makeNewFile output toDo songNames cleanNames | null toDo = (unwrap result, reverse cleanNames)
   where
    unwrap = toLazyByteString
    result = songNames <> separator <> output
    separator = B.word8 0
  makeNewFile totalPayload (x : newFiles) totalNames cleanNames = makeNewFile newBs newFiles newName newCleanNames
   where
    (p, bytes) = x
    -- 64 bit header (# of bytes of data), midi file data.
    newBs = totalPayload <> numBytes <> newPayload
    newName = totalNames <> B.lazyByteString fileName <> slashB
    newCleanNames = cleanName : cleanNames

    numBytes = B.int64LE (LBS.length bytes)
    cleanName = takeFileName (dropExtension p)
    fileName = LBSC.pack cleanName
    newPayload = B.lazyByteString bytes
    slashB = B.char8 '/'
  makeNewFile _ _ _ _ = error ""
  makeAllFiles :: [[(FilePath, LBS.ByteString)]] -> [(FilePath, LBS.ByteString, [String])]
  makeAllFiles l = zipWith go l [0 :: Int ..]
   where
    go ungrouped i = (path </> "midi" </> printf "batch%04d.bin" i, bytes, names)
     where
      (bytes, names) = makeNewFile mempty ungrouped mempty []

-- insert /midi/<unzipped contents of file.7z arg>

writeFiles :: [(FilePath, LBSC.ByteString)] -> IO ()
writeFiles = mapM_ (uncurry LBS.writeFile)

-- insert name lookup header

writeNames :: FilePath -> [(FilePath, [String])] -> IO ()
writeNames path names = Prelude.writeFile (joinPath [path, "midi", "lookup.txt"]) content
 where
  content = unlines $ map encode names
  encode (fp, ns) = (takeFileName fp ++ "/") ++ intercalate "/" ns

-- insert index.html

makeIndex :: FilePath -> [(FilePath, Int)] -> IO ()
makeIndex path songs = Prelude.writeFile (joinPath [path, "index.html"]) . content =<< getCurrentTime
 where
  content t = indexHtmlA ++ elements t ++ indexHtmlB
  songsOrdered = sortBy (\(a, _) (b, _) -> compare a b) songs
  elements t = join $ map (\(p, s) -> indexHtmlElement (takeFileName p) (date t) (show s)) songsOrdered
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

loginAndDeploy :: FilePath -> Maybe String -> IO String
loginAndDeploy path apiToken = do
  withCurrentDirectory path $ do
    when (isNothing apiToken) $
      callProcess "npx" ["wrangler", "login"]
    out <- deployProj
    result <- getUrl out
    maybe deployProj pure result
 where
  getUrl :: String -> IO (Maybe String)
  getUrl = pure . findUrl . filter (isInfixOf "http") . lines
  deployProj = readProcess "npx" ["wrangler", "deploy"] []
  findUrl links = if not (null links) then Just (last links) else Nothing

-- print server URL

-- todo finish (maybe catpture stdout from wrangler deploy and pattern match URLs and get the last one)
finalPrint :: IO ()
finalPrint = putStrLn "Done!"

-- orchestration

uploadServer :: FilePath -> IO ()
uploadServer zipPath = do
  System.IO.Temp.withSystemTempDirectory "wrangler-midi-server-staging" $ \staging -> do
    apiToken <- lookupEnv "CLOUDFLARE_API_TOKEN"
    putStr (if isNothing apiToken then "Warning: no CF API token found." else "")
    let contentDir = staging </> "midi"
    Directory.createDirectoryIfMissing True contentDir
    putStrLn ("Temporary directory being used for staging server: " ++ staging)
    setupFolder staging
    putStrLn "Extracting songs..."
    songData <- getSongs zipPath
    putStrLn ("Inserting songs at " ++ contentDir ++ "...")
    let groupedFiles = createGroupedFiles staging (concatSongs songData)
        (ps, bss, nss) = unzip3 groupedFiles
    writeFiles (zip ps bss)
    writeNames staging (zip ps nss)
    ls <- Directory.listDirectory contentDir
    files <- getFileSizeFromPaths contentDir ls
    makeIndex contentDir files
    putStrLn "Temporarily installing wrangler..."
    installWrangler staging
    putStrLn "Deploying server..."
    link <- loginAndDeploy staging apiToken
    finalPrint
