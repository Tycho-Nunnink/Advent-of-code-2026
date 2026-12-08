-- seed = "abcde"
-- start = 60
-- len = 8

-- Input
seed = "vgbkdrqc"
start = 1279 + 100000000000000
len = 16
initLen = length seed

-- De eerste vrij naïve oplossing
nextItter :: (Int, String) -> (Int, String)
nextItter (i, s) = (i + 1, s ++ reverse (take i (drop (i - 1) s)))

main1 :: IO ()
main1 = putStrLn
      . take len
      . drop (start - 1)
      . snd
      . head
      . dropWhile ((< start + len - 1) . length . snd)
      $ iterate nextItter (1, seed)

-- 2e graads vergelijking oplossen
whatItter :: Int -> Int
whatItter i | i <= initLen = 0
            | otherwise = ceiling $ sqrt(2 * (fromIntegral i - fromIntegral initLen) + 0.25) - 0.5

atIndex :: Int -> Char
atIndex i | i <= initLen = seed !! (i - 1)
          | otherwise = atIndex $ n + initLen + (n * (n + 1) `div` 2) - i
          where n = whatItter i

main = putStrLn $ map atIndex [start..start + len - 1]
