import Data.Array (Array, array, bounds, (!))
import Data.Ix (Ix, range, inRange)
import Data.Bool (bool)
import Data.Maybe (fromMaybe)

(!?) :: Ix i => Array i e -> i -> Maybe e
(!?) a i | inRange (bounds a) i = Just $ a ! i
         | otherwise = Nothing
infixl 9 !?

countSquares :: Array (Int, Int) Bool -> Int
countSquares a = sum . map countSquaresAt . range $ bounds a
    where countSquaresAt :: (Int, Int) -> Int
          countSquaresAt i@(x, y)
            | not (a ! i) = 0
            | otherwise = sum . map checkSquare
                        $ [(n, m) | n <- [1..fst (snd $ bounds a) - x]
                                  , m <- [0..snd (snd $ bounds a) - y]]
            where checkSquare :: (Int, Int) -> Int
                  checkSquare (n, m) = bool 0 1 . all (fromMaybe False . (a !?))
                                  $ [ (x + n, y + m)
                                    , (x + n - m, y + n + m)
                                    , (x - m, y + n)]
                                -- $ [(x + x', y + y') | x' <- [0, n], y' <- [0, n]]

toArray :: [[a]] -> Array (Int, Int) a
toArray xs = array ((1, 1), (length xs, length $ head xs))
           $ concatMap (\(n, xs) -> zip (map (n,) [1..]) xs)
           $ zip [1..] xs

main = interact
     $ (++ "\n")
     . show
     . (\a -> a `seq` countSquares a)
     . toArray
     . map (map (== '#'))
     . lines
