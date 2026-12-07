import Data.List.Split (splitOn, splitOneOf)
import Data.List (intersect)
import Data.Map (Map, fromListWith, toList, size, (!))
import Data.Set (Set, fromList, union, difference, singleton, member)
import qualified Data.Set as S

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

calcDistance :: Map Int [Int] -> Int -> Int -> Int
calcDistance m a b = fst . head . filter (member b . snd) . zip [0..] . map snd $ iterate nextItter (singleton a, singleton a)
-- calcDistance m a b = iterate nextItter (singleton a, singleton a)
    where nextItter :: (Set Int, Set Int) -> (Set Int, Set Int)
          nextItter (a, c) = let c' = fromList . concatMap (m !) $ S.toList c
                             in (a `union` c', c' `difference` a)

main1 :: IO ()
main1 = interact $ \s ->
    let m = toMap . map (map read . splitOneOf "-,") $ lines s
        c = findCorner m
    in (++ "\n") . show . middle $ findDiag m [] c

main :: IO ()
main = interact $ \s ->
    let m = toMap . map (map read . splitOneOf "-,") $ lines s
        ds = map (calcDistance m 2026) [1, 2, 3]
        w = floor . sqrt . fromIntegral $ size m
        posibs = [(x, y) | x <- [(-w)..3 * w], y <- [(-w).. 3 * w]
                         , abs (x - 47) + abs (y - 30) == ds !! 0
                         , abs (x - 29) + abs (y - 59) == ds !! 1
                         , abs (x - 56) + abs (y - 35) == ds !! 2]
    in (++ "\n") . show $ posibs
