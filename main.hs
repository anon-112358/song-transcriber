module Main where

fib :: Int -> [Int]
fib i = reverse $ iterate (\lst@(a : b : _) -> (a + b) : lst) [1, 0] !! i

ps :: Int -> [Int]
ps i = filter (\n -> (not $ n == 1) && (length (filter (\i -> mod n i == 0) [1 .. floor . sqrt . fromIntegral $ n]) == 1)) [0 .. i]

main :: IO ()
main = do
  print (fib 7)
  print (ps 20)