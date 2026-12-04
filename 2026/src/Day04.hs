module Day04 (parse, part1, part2) where

import Data.List (transpose)

type Day = [String]

listToMaybe :: [a] -> Maybe a
listToMaybe [] = Nothing
listToMaybe (x:_) = Just x

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf i xs = chunk:chunksOf i chunks
    where
        (chunk, chunks) = splitAt i xs

-- Parsing
parse :: String -> Day -- adjust type per puzzle
parse = lines

checkPart :: [Char] -> Bool
checkPart part = case noQuestion of 
    Nothing -> True
    Just h -> all (\t -> t == '?' || h == t) part
    where
        noQuestion = listToMaybe $ filter (\x -> x /= '?') part

tryBarWith :: String -> Int -> Bool
tryBarWith code size = all checkPart chunks
    where
        chunks = transpose $ chunksOf size code

shortest :: String -> Int
shortest x = head $ tryBarWith x `filter` [1..]  

-- Part 1
part1 :: Day -> Int
part1 xs = sum $ shortest <$> xs

-- Part 2
part2 :: Day -> Int
part2 xs = shortest $ concat xs
