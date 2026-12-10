{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

import Data.List (transpose, group)

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks n xs = take n xs : chunks n (drop n xs)

ok :: Int -> String -> Bool
ok p = all ((<= 1) . length . group . filter (/= '?')) . transpose . chunks p

check :: String -> Int
check xs = head [n | n <- [1..], ok n xs]

solve1 :: [String] -> Int
solve1 = sum . map check

main :: IO ()
main = do
    input <- lines <$> readFile "input"
    print $ solve1 input
