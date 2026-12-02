import Data.List (sortBy)
toNum :: Char -> Int
toNum 'o' = 1
toNum 'y' = 2
toNum 'g' = 3
toNum 'b' = 4
toNum 'v' = 5
toNum 'r' = 6

calcDistance :: Int -> Int -> Int
calcDistance x c = x + if d == 0 then 6 else d
    where d = (c - x) `mod` 6

main :: IO ()
main = interact
     $ (++"\n")
     . show
     . foldl calcDistance 0
     . sortBy (flip compare)
     . map toNum
     . filter (`elem` "roygbv")
