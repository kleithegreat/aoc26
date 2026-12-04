{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

import Data.List (sort, sortOn, group)
import Data.Ord (Down(..))

solve1 :: [Int] -> Int
solve1 = foldl' (\a (_, x) -> a * x) 1 . take 3 . sortOn (Down . fst) . map (\x -> (length x, head x)) . group . sort

solve2 :: [Int] -> Int
solve2 = foldl' (\a (_, x) -> a * x) 1 . take 3 . sortOn fst . map (\x -> (length x, head x)) . group . sort

main :: IO()
main = do
    input <- lines <$> readFile "input"
    let ints = map read input :: [Int]
    print $ solve1 ints
    print $ solve2 ints