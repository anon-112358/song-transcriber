module ArgsParse where

import CreateOnlineDb (uploadServer)

parse :: [String] -> IO ()
parse args
    | [_, b] <- args = uploadServer b
    | args `elem` [[], ["-h"], ["--help"]] = help
    | otherwise = putStrLn "Unknown command or option."
  where
    help =
        putStrLn
            "\
            \Usage: song-transcriber  [options]\n\
            \Commands:\n\
            \  db <path-to-midi-zip.zip>\n\
            \      Create the online database that songs are pulled from.\n\
            \\n\
            \  Requirements:\n\
            \    - npm and npx available on PATH\n\
            \    - A Cloudflare account, either:\n\
            \        * able to be logged in via your browser, or\n\
            \        * provided through the CLOUDFLARE_API_TOKEN environment variable\n\
            \\n\
            \\n\
            \Options:\n\
            \  -h, --help    Show this help message and exit.\n\
            \"