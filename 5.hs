import Numeric (showOct)
import Data.Char (intToDigit)
import Data.List (delete)
import Data.Set (Set, fromList, toList, singleton, difference, union)

dedup :: [Int] -> [Int]
dedup = toList . fromList

repl :: Char -> Char -> Char -> [Char] -> [Char]
repl a b a' xs | a == a' = b:xs
               | otherwise = a':xs

coolInit :: [a] -> [a]
coolInit [] = []
coolInit xs = init xs

coolRead :: String -> Int
coolRead [] = 0
coolRead s = read s

-- Input:
-- [*8] [8] [oct] [/2] [*9] [1->9] [0->9] [bksp] [2]

funcs :: [String -> String]
funcs = [
    dropWhile (== '0') . show . (*8) . coolRead,
    (++"8"),
    dropWhile (== '0') . ($ "") . showOct . coolRead,
    dropWhile (== '0') . show . (`div` 2) . coolRead,
    dropWhile (== '0') . show . (*9) . coolRead,
    foldr (repl '1' '9') "",
    foldr (repl '0' '9') "" . show . coolRead,
    coolInit,
    (++"2")
    ]

funcs' = [
    (++"9"),
    dropWhile (== '0') . show . (*9) . coolRead,
    dropWhile (== '0') . ($ "") . showOct . coolRead,
    dropWhile (== '0') . show . (`div` 2) . coolRead,
    foldr (repl '1' '9') "",
    coolInit
    ]

res1 :: [String -> String] -> [String]
res1 fs = [a . b $ c ""| a <- fs, b <- fs, c <- fs]

getNext :: [String -> String] -> String -> [String]
getNext fs s = filter ((<= 4) . length) $ map ($ s) fs

res2 :: [String -> String] -> Set String -> Set String -> Set String
res2 fs s ns
    | null ns = s
    | otherwise = res2 fs s' (ns' `difference` s)
    where ns' = fromList . concatMap (getNext fs) $ toList ns
          s'  = s `union` ns'


main1 :: IO ()
main1 = print
      . sum
      . dedup
      . map coolRead
      . res1
      $ id:funcs

main :: IO ()
main = print
     . sum
     . map coolRead
     . toList
     $ res2 funcs (singleton "") (singleton "")
