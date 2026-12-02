module Day02 (parse, part1, part2) where

import qualified Control.Monad.State as St
import Data.List (sortBy, sort)
import Data.Functor (($>), (<$>))
import qualified Data.Map as Map

type Day = String
type State a = St.State (Map.Map Char Int) a

counts :: String -> Map.Map Char Int
counts = foldr ( Map.alter addOne ) Map.empty 
    where 
        addOne Nothing = Just 1
        addOne (Just x) = Just (x + 1)

backwards :: Char -> String
backwards x = take 6 $ dropWhile (\y -> y /= x) bck
    where 
      bck = cycle $ reverse  "roygbv"

waypoints :: String
waypoints =  cycle "roygbv"

getFurthest :: Char -> State (Maybe Char)
getFurthest x = do
    s <- St.get
    case first (backwards x) s of
      Nothing -> return Nothing
      Just found -> St.put ( Map.adjust (\x -> x - 1) found s )  $> Just found

getAll :: Char -> State String
getAll x = getFurthest x >>= next
    where
        next :: Maybe Char -> State String
        next Nothing = return ""
        next (Just found) = (found:) <$> getAll found


first :: String -> Map.Map Char Int -> Maybe Char
first [] _ = Nothing
first (x:xs) map = case  (map Map.!? x) of
    Nothing -> first xs map
    Just 0 -> first xs map
    Just _ -> Just x

-- Parsing
parse :: String -> Day -- adjust type per puzzle
parse x = x

notValid :: Char -> Bool
notValid x = x `notElem` "roygbv"

doOne :: String -> String -> Int -> Int
doOne [] _ x = x
doOne _ [] x = x
doOne (x:xs) (y:ys) c
 | notValid x = c 
 | x == y && c == 0 = doOne xs ys (c+6)
 | x == y = doOne xs ys (c+1)
 | otherwise = doOne (x:xs) (ys) (c+1)

-- Part 1
part1 :: Day -> Int
part1 xs = (doOne xs waypoints 0) - 1

-- Part 2
part2 :: Day -> Int
part2 xs = doOne largre waypoints 0
    where
      largre = St.evalState (getAll 'r') (counts xs)
