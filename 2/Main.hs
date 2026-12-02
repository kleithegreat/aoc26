import Data.List (sortBy)

colorNum :: Char -> Int
colorNum 'r' = 1
colorNum 'o' = 2
colorNum 'y' = 3
colorNum 'g' = 4
colorNum 'b' = 5
colorNum 'v' = 6

dist :: Char -> Char -> Int
dist x y
    | a < b = b - a
    | otherwise = b - a + 6
    where
        a = colorNum x
        b = colorNum y

solve1 :: String -> Int
solve1 [_] = 0
solve1 (x:y:xs) = dist x y + solve1 (y:xs)

myCmp :: Char -> Char -> Ordering
myCmp x y = compare b a where
    a = if x == 'r' then 7 else colorNum x
    b = if y == 'r' then 7 else colorNum y

solve2 :: String -> Int
solve2 = solve1 . sortBy myCmp

main :: IO()
main = do
    input <- readFile "input"
    print $ solve1 ('r':input)
    print $ solve2 ('r':input)