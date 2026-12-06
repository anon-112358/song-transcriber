module Main where

main :: IO ()
main = do
  print (filter (\n -> length (filter (\i -> mod n i == 0) [1 .. floor . sqrt . fromIntegral $ n]) == 1) [0 .. 100])