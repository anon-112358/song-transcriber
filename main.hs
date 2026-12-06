module Main where

fib :: Int -> [Int]
fib i = reverse $ iterate _fib [1, 0] !! i

_fib :: [Int] -> [Int]
_fib lst = ((lst !! 0) + (lst !! 1)) : lst

main :: IO ()
main = do
  print (fib 7)