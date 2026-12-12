module Main where

import ArgsParse (parse)
import System.Environment (getArgs)

main :: IO ()
main = do
    args <- getArgs
    parse args