module Day08 (parseDay, part1, part2) where

import NanoParsec (number, runParser, str, string)

type Day = (String, Int, Int)

parseDay :: String -> Day
parseDay = runParser parser
  where
    parseSeed = string "Seed: " >> str <* string "\n"
    parseStart = string "Password start: " >> number <* string "\n"
    parseLength = string "Password length: " >> number
    parser = (,,) <$> parseSeed <*> parseStart <*> parseLength

buildString :: Int -> String -> String
buildString i s = next ++ buildString (i + 1) (tail s ++ next)
  where
    next = reverse $ take i s

password :: Day -> String
password (start, from, l) = pwd
  where
    s = start ++ buildString 1 start
    pwd = take l $ drop (from - 1) s

-- Part 2
part1 :: Day -> String
part1 = password

-- start size idx
getSegment :: Int -> (Int, Int)
getSegment = getSegment' 0
  where
    getSegment' size at
      | at < size = (size, at)
      | otherwise = getSegment' (size + 1) (at - size)

characterAt :: [a] -> Int -> a
characterAt inp idx
  | idx < length inp = inp !! idx
  | otherwise = characterAt inp (mappedIndex (size, at))
  where
    (size, at) = getSegment (idx - length inp)
    mappedIndex (s, i) = 2 * s - 2 - i

-- part2 :: Day -> String
part2 :: Day -> String
part2 (start, from, l) = f <$> range
  where
    f = characterAt start
    f' = 100000000000000 + from
    range = [f' - 1 .. f' - 2 + l]
