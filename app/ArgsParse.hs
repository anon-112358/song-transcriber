module ArgsParse where

import System.Environment (getArgs)
import System.Exit ()

parse :: IO ()
parse = do
    let a = getArgs
    return ()