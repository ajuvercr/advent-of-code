{-# LANGUAGE TupleSections #-}
module Day03 (parse, part1, part2) where

import qualified Data.Set as Set

type Day = ([(Int, Int)], Int, Int)

-- Parsing
parse :: String -> Day -- adjust type per puzzle
parse input = (s, length ls, length $  (snd. head) ls)
    where
        s = concatMap addOne ls'
        ls :: [(Int, [(Int, Char)])]
        ls = zip [0..] $ zip [0..] <$> lines input
        ls' :: [(Int, (Int, Char))]
        ls' = concatMap (\(i, xs) -> (i,) <$> xs) ls
        addOne (x, (y, '#')) = [(x, y)]
        addOne _ = []


-- Part 1
part1 :: Day -> Int
part1 (trees, w, h) = sum $ checkRow <$> [0..h]
    where
        xs = Set.fromList trees
        checkRow row = sum $ checkCol row <$> [0..w]
        checkCol row col = sum $ checkSize row col <$> [1..w]
        checkSize row col size 
            | all (`Set.member` xs) corners = 1
            | otherwise = 0
            where
                corners = [(x, y) | x <- [row, row+size], y <- [col, col+size]]

-- Part 2
part2 :: Day -> Int
part2 (trees, _, _) = sum $ isSquare <$> trees
    where
        xs = Set.fromList trees
        isSquare start = sum $ isSquare' start <$> trees
        isSquare' (x1, y1) (x2, y2) 
            | not ( dx > 0 && dy >= 0 ) = 0
            | all (`Set.member` xs) corners = 1 
            | otherwise = 0
            where
                corners = [(x1, y1), (x2, y2), (x1 - dy, y1 + dx), (x2 - dy, y2 + dx)]
                (dx, dy) = (x2 - x1, y2 - y1)

