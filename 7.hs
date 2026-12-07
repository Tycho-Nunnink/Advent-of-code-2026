import Data.Map (Map, fromList, (!))
import Data.List.Split (splitOn)

toMap :: [String] -> Map String [String]
toMap = fromList . map (\s -> let (k:_:vs) = words s in (k, vs))

calcPos :: String -> Map String [String] -> (Int, Int)
calcPos s m = case m ! s of
                   ["at", p] -> let [a,b] = map read $ splitOn "," p in (a, b)
                   ["between", a, _, b] -> let (x1, y1) = calcPos a m
                                               (x2, y2) = calcPos b m
                                           in ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
                   [dp, _, a] -> let [dx, dy] = map (read . dropWhile (== '+')) $ splitOn "," dp
                                     (x, y) = calcPos a m
                                 in (x + dx, y + dy)

main :: IO ()
main = interact $ (++ "\n") . show . calcPos "X" . toMap . lines
