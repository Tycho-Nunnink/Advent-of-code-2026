nextItter :: (Int, String) -> (Int, String)
nextItter (i, s) = (i + 1, s ++ reverse (take i (drop (i - 1) s)))

-- seed = "abcde"
-- start = 60
-- len = 8

-- Input
seed = "vgbkdrqc"
start = 1279 -- + 100000000000000
len = 16

main :: IO ()
main = putStrLn
     . take len
     . drop (start - 1)
     . snd
     . head
     . dropWhile ((< start + len - 1) . length . snd)
     $ iterate nextItter (1, seed)
