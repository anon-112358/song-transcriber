import Data.ByteString (toFilePath)
import Distribution.Compat.Internal.TempFile (
    createTempDirectory,
 )
import System.Directory (getTemporaryDirectory, withCurrentDirectory)
import System.FilePath (joinPath)
import System.Process (callProcess)

-- check that user has all required tools (npm, npx, and 7z) in their PATH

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

-- get unzipped files into temporary directory

addMidi :: String -> IO ()
addMidi file = do
    basePath <- tempFolderPath
    let path = joinPath [basePath, "temp"]
    callProcess "7z" ["e", "-y", "-bso0", "-bsp0", "-o" ++ path, file]

-- discover all files

-- chunk files together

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