import Data.List.Split (splitOn, splitOneOf)
import Data.List (intersect)
import Data.Map (Map, fromListWith, toList, size, (!))

toMap :: [[Int]] -> Map Int [Int]
toMap = fromListWith (++) . concatMap toTup
    where toTup :: [Int] -> [(Int, [Int])]
          toTup (x:xs) = concatMap (\x' -> [(x, [x']), (x', [x])]) xs

findCorner :: Map Int [Int] -> Int
findCorner = fst . head . filter ((== 2) . length . snd) . toList

findDiag :: Map Int [Int] -> [Int] -> Int -> [Int]
findDiag m prevs i =
    let ortho = [i' | i' <- m ! i, i' `notElem` prevs]
        next  = [i' | i' <- (m ! head ortho) `intersect` (m ! (ortho !! 1))
                         , i' /= i]
    in if null ortho then [i] else i:findDiag m ortho (head next)

middle :: [a] -> a
middle xs = xs !! (length xs `div` 2)

main :: IO ()
main = interact $ \s ->
    let m = toMap . map (map read . splitOneOf "-,") $ lines s
        c = findCorner m
    in (++ "\n") . show . middle $ findDiag m [] c
