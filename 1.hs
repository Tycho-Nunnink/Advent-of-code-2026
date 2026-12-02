import Data.Map (assocs, fromListWith)
import Data.List (sortBy)
import Data.Function (on)

freqs2 :: [Int] -> [(Int, Int)]
freqs2 = sortBy (compare `on` snd)
       . assocs
       . fromListWith (+)
       . map (, 1)

freqs1 :: [Int] -> [(Int, Int)]
freqs1 = sortBy (flip compare `on` snd)
       . assocs
       . fromListWith (+)
       . map (, 1)

main :: IO ()
main = interact
     $ (++ "\n")
     . show
     . product
     . take 3
     . map fst
     . freqs2
     . map read
     . words
