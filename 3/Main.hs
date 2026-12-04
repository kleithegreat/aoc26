{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

check :: [String] -> Int -> Int -> Int -> Int
check grid x y l = let
    tl = grid !! y !! x
    tr = grid !! y !! (x + l)
    bl = grid !! (y + l) !! x
    br = grid !! (y + l) !! (x + l)
    in if tl == '#' && tr == '#' && bl == '#' && br == '#' then 1 else 0

solve1 :: [String] -> Int
solve1 grid = let
    h = length grid
    w = length $ head grid
    in sum [check grid x y l | x <- [0..h-1],
                               y <- [0..w-1],
                               l <- [1..min (h-1-y) (w-1-x)]]

main :: IO()
main = do
    input <- lines <$> readFile "input"
    print $ solve1 input
