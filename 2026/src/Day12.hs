{-# LANGUAGE TupleSections #-}

module Day12 (parseDay, part1, part2) where

import qualified Control.Monad.State as St
import Data.List (intercalate, transpose)
import qualified Data.Map as M
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Set as S
import Debug.Trace (trace, traceShow)
import NanoParsec (Parser, checkStr, delimitered, item, runParser, star, string)
import Utils ((?:))

insertSet :: (Ord a) => a -> [a] -> [a]
insertSet = insertSetBy compare

-- |  The 'insertSetBy' function is the non-overloaded version of 'insertSet'.
insertSetBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertSetBy cmp = loop
  where
    loop x [] = [x]
    loop x (y : ys) = case cmp x y of
      LT -> x : y : ys
      EQ -> x : ys
      GT -> y : loop x ys

data Dir = U | D | L | R deriving (Eq, Show, Ord)

invDir :: Dir -> Dir
invDir U = D
invDir D = U
invDir L = R
invDir R = L

type Coord = (Int, Int)

type Day = [(Char, String, Map)]

type Map = M.Map (Dir, Dir) Int

dirsToSign :: [(Dir, Dir)] -> Char
dirsToSign [] = ' '
dirsToSign [(L, D)] = '┓'
dirsToSign [(R, D)] = '┏'
dirsToSign [(R, U)] = '┗'
dirsToSign [(L, U)] = '┛'
dirsToSign [(R, L)] = '━'
dirsToSign [(D, U)] = '┃'
dirsToSign [(L, U), (R, D)] = '🮨'
dirsToSign [(L, D), (R, U)] = '🮩'
dirsToSign [(L, D), (R, D), (R, L)] = '┳'
dirsToSign [(L, U), (R, U), (R, L)] = '┻'
dirsToSign [(D, U), (L, U), (L, D)] = '┫'
dirsToSign [(D, U), (R, U), (R, D)] = '┣'
dirsToSign [(D, U), (L, U), (L, D), (R, U), (R, D), (R, L)] = '╋'
dirsToSign x = traceShow x '#'

($+) :: Coord -> Coord -> Coord
(x1, y1) $+ (x2, y2) = (x1 + x2, y1 + y2)

isDouble :: String -> Bool
isDouble ('\n' : '\n' : _) = True
isDouble _ = False

d :: Dir -> Int -> Coord
d U i = (i, 0)
d L i = (0, i)
d R i = (i * 2, i)
d D i = (i, i * 2)

otherDirs :: Dir -> [Dir]
otherDirs x = (x /=) `filter` [U, D, L, R]

directions :: [Coord]
directions = [(0, 1), (0, -1), (1, 0), (-1, 0)]

insertExists :: (Ord a) => a -> St.State (S.Set a) Bool
insertExists it = do
  s <- St.get
  St.modify (S.insert it)
  return $ S.member it s

dijkstra :: (Ord a) => (a -> [(Int, a)]) -> a -> (a -> Maybe Int) -> Maybe Int
dijkstra neighs start end = St.evalState (dijkstra' [(0, start)]) S.empty
  where
    -- dijkstra' :: a -> St.State (S.Set a) (Maybe Int)
    dijkstra' [] = pure Nothing
    dijkstra' ((score, v) : xs) = step (end v)
      where
        dijkstra'' True = dijkstra' xs
        dijkstra'' False = dijkstra' $ foldr (insertSet . addScore score) xs (neighs v)
        step Nothing = insertExists v >>= dijkstra''
        step (Just x) = pure $ Just (x + score)

    addScore v (score, value) = (score + v, value)

toMaybe :: a -> Bool -> Maybe a
toMaybe v True = Just v
toMaybe _ False = Nothing

dirs :: String -> Map
dirs inp = M.fromList list
  where
    dots :: String -> Coord -> [Coord]
    dots ('\n' : xs) (_, j) = dots xs (0, j + 1)
    dots ('.' : xs) (i, j) = (i, j) : dots xs (i + 1, j)
    dots (_ : xs) (i, j) = dots xs (i + 1, j)
    dots _ _ = []
    points :: S.Set Coord
    points = S.fromList $ dots inp (0, 0)
    connections' coord = (1,) <$> (`S.member` points) `filter` (($+ coord) <$> directions)
    m = (`div` 2) . length . lines $ inp
    list = (\(a, b) -> ((a, b),) <$> dijkstra connections' (d a m) (toMaybe 0 . (== d b m))) `mapMaybe` [(a, b) | a <- [U, D, L, R], b <- otherDirs a]

dirCoord :: Dir -> Coord
dirCoord U = (0, -1)
dirCoord D = (0, 1)
dirCoord L = (-1, 0)
dirCoord R = (1, 0)

connections :: M.Map Char Map -> M.Map Coord Char -> (Coord, Dir) -> [(Int, (Coord, Dir))]
connections m cm (c, incomingDir) = maybe [] targets foundMap
  where
    foundMap = cm M.!? c >>= (m M.!?)
    -- connections is called for a location and a direction
    -- you try all other directions, and see how far they are (if they exist)
    -- those are then next targets
    targets m' = catMaybes $ [(,(c $+ dirCoord d', invDir d')) . (1 +) <$> (m' M.!? (incomingDir, d')) | d' <- otherDirs incomingDir]

dirsRec :: M.Map Char Map -> String -> Map
dirsRec mm st = M.fromList list
  where
    dots :: String -> Coord -> M.Map Coord Char
    dots ('\n' : xs) (_, j) = dots xs (0, j + 1)
    dots (c : xs) (i, j) = M.insert (i, j) c $ dots xs (i + 1, j)
    dots _ _ = M.empty
    letterMap = dots st (0, 0)
    conn = connections mm letterMap
    isEnd dir (tryingCoord, tryingDir)
      | coord == tryingCoord = (0 +) <$> thisMap M.!? (tryingDir, dir)
      | otherwise = Nothing
      where
        thisMap = mm M.! (letterMap M.! coord)
        coord = d dir m
    m = (`div` 2) . length . lines $ st
    list = (\(a, b) -> ((a, b),) <$> dijkstra conn (d a m, a) (isEnd b)) `mapMaybe` [(a, b) | a <- [U, D, L, R], b <- otherDirs a]

parseMap :: Parser (Char, String, Map)
parseMap = (,,) <$> name <*> fullLine <* string "\n\n" <*> (dirs <$> fullLine)
  where
    name = string "Room \"" *> item <* string "\":\n\n"
    fullLine = star $ checkStr (not . isDouble) >> item

parseDay :: String -> Day
parseDay = runParser (delimitered "\n\n" parseMap)

padRight :: Int -> Char -> String -> String
padRight to w s
  | l > to = s
  | otherwise = replicate (to - l) w ++ s
  where
    l = length s

tracePart :: Day -> (Char, String, Map) -> String
tracePart x (_, p, m) = (letter <$> p) ++ "\n" ++ padded
  where
    letterToSign m' (c, _, y) = M.insert c (dirsToSign $ S.toList $ ks y) m'
    signs = foldl letterToSign M.empty x
    ks y = S.fromList $ rightSide <$> M.keys y
    rightSide (a, b)
      | a > b = (a, b)
      | otherwise = (b, a)
    letter c = (signs M.!? c) ?: c
    leftToRight = m M.!? (L, R) ?: 0
    padded = padRight 19 ' ' (show leftToRight)

recur :: Day -> Day
recur x = its <$> x
  where
    masterMap ((c, _, m) : xs) = M.insert c m $ masterMap xs
    masterMap [] = M.empty
    mm = masterMap x
    its (c, st, _) = (c, st, dirsRec mm st)

recurX :: Int -> (a -> a) -> a -> [a]
recurX i f a = take i $ iterate f a

mastermap :: [Day] -> M.Map Char [String]
mastermap = foldl fold M.empty
  where
    fold m day = foldl (d' day) m day
    d' day m this@(c, _, _) = M.insertWith (++) c [tx] m
      where
        tx = tracePart day this

lined :: [String] -> String
lined xs = unlines $ intercalate "  " <$> xs'
  where
    xs' :: [[String]]
    xs' = transpose $ lines <$> xs

printDay1 :: Day -> Int
printDay1 (('T', _, m) : _) = m M.! (L, R)
printDay1 (_ : xs) = printDay1 xs
printDay1 [] = 0

-- Part 2
part1 :: [(Char, String, Map)] -> [Int]
part1 x = trace' (printDay1 $ head ds) <$> M.toList (mastermap ds)
  where
    ds = reverse $ recurX 10 recur x
    trace' value (k, v) = trace ("room " ++ show k ++ "\n" ++ lined v ++ "\n\n") value

-- Part 2
part2 :: Day -> Int
part2 _ = 2026
