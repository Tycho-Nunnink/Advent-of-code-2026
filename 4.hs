import Data.List.Split (chunksOf)

calcLen :: String -> Int
calcLen s = head . filter validLen $ [1..length s]
    where validLen :: Int -> Bool
          validLen n = let cs = chunksOf n s
                       in all noOverlap
                              [(a, b) | a <- cs, b <- cs]

          noOverlap :: (String, String) -> Bool
          noOverlap = all (\(a, b) -> b == '?' || a == '?' || a == b)
                    . uncurry zip

main' :: IO ()
main' = interact $ (++ "\n") . show . sum . map calcLen . lines

main :: IO ()
main = interact $ (++ "\n") . show . calcLen . filter (/= '\n')
