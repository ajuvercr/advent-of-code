module Day01 (parse, part1, part2) where

import Data.List (sortBy, sort)
import qualified Data.Map as Map

parse :: String -> [Int]
parse xs = read <$> lines xs

getList ::  [Int] -> [(Int, Int)]
getList xs = values
 where
    swap (a, b) = (b, a)
    values = swap <$> (Map.toList counted)
    counted = foldr ( Map.alter addOne ) Map.empty xs 
    addOne Nothing = Just 1
    addOne (Just x) = Just (x + 1)

part1 :: [Int] -> Int
part1 xs = v
  where
    v = foldl (*) 1 top
    top = snd <$> take 3 values
    values = sortBy (flip compare) $ getList xs

part2 :: [Int] -> Int
part2 xs = v
  where
    v = foldl (*) 1 top
    top = snd <$> take 3 values
    values = sort $ getList xs
