module Main where

import ArgsParse (parse)
import GHC.IO.Handle (BufferMode (LineBuffering))
import System.Environment (getArgs)
import System.IO (hSetBuffering, stdout)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    args <- getArgs
    parse args