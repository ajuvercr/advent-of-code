{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module Day12 (parseDay, part1, part2) where

import qualified Control.Monad.State as St
import qualified Data.Map as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Debug.Trace (trace, traceShow)
import NanoParsec (Parser, char, check, checkStr, delimitered, item, number, oneOf, runParser, star, strAll, string)
import Utils (traceOutput, (?:))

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

type Shape = [Coord]

type Tree = (Coord, [Int])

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
dirsToSign [(L, U), (R, D)] = '╱'
dirsToSign [(L, D), (R, U)] = '╲'
dirsToSign [(L, D), (R, D), (R, L)] = '┳'
dirsToSign [(L, U), (R, U), (R, L)] = '┻'
dirsToSign [(D, U), (L, U), (L, D)] = '┫'
dirsToSign [(D, U), (R, U), (R, D)] = '┣'
dirsToSign [(D, U), (L, U), (L, D), (R, U), (R, D), (R, L)] = '╋'
dirsToSign x = traceShow x '#'

($+) :: Coord -> Coord -> Coord
(x1, y1) $+ (x2, y2) = (x1 + x2, y1 + y2)

(?) :: Bool -> a -> a -> a
(?) True x _ = x
(?) False _ y = y

infixr 1 ?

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
insertExists item = do
  s <- St.get
  St.modify (S.insert item)
  return $ S.member item s

dijkstra :: (Ord a) => (a -> [(Int, a)]) -> a -> a -> Maybe Int
dijkstra neighs start end = St.evalState (dijkstra' [(0, start)]) S.empty
  where
    -- dijkstra' :: a -> St.State (S.Set a) (Maybe Int)
    dijkstra' [] = pure Nothing
    dijkstra' ((score, v) : xs)
      | v == end = pure $ Just score
      | otherwise = insertExists v >>= dijkstra''
      where
        dijkstra'' True = dijkstra' xs
        dijkstra'' False = dijkstra' $ foldr (insertSet . addScore score) xs (neighs v)
    addScore v (score, value) = (score + v, value)

floydWarshall :: String -> M.Map (Coord, Coord) Int
floydWarshall inp = foldl apply startingConnections things
  where
    dots :: String -> Coord -> [Coord]
    dots ('\n' : xs) (_, j) = dots xs (0, j + 1)
    dots ('.' : xs) (i, j) = (i, j) : dots xs (i + 1, j)
    dots (_ : xs) (i, j) = dots xs (i + 1, j)
    dots _ _ = []
    points :: S.Set Coord
    points = S.fromList $ dots inp (0, 0)
    ps = S.toList points
    connections coord = (coord,) <$> (`S.member` points) `filter` (($+ coord) <$> directions)
    startingConnections = M.fromList $ ((,1) <$> connections `concatMap` points) ++ ((\x -> ((x, x), 0)) <$> ps)
    things = [(i, j, k) | k <- ps, i <- ps, j <- ps]
    apply :: M.Map (Coord, Coord) Int -> (Coord, Coord, Coord) -> M.Map (Coord, Coord) Int
    apply m (i, j, k) = case (m M.!? (i, j), m M.!? (i, k), m M.!? (k, j)) of
      (Nothing, Just x, Just y) -> M.insert (i, j) (x + y) m
      (Just z, Just x, Just y)
        | z > x + y -> M.insert (i, j) (x + y) m
      _ -> m

dirs :: String -> M.Map (Dir, Dir) Int
dirs inp = M.fromList list
  where
    map' = floydWarshall inp
    m = (`div` 2) . length . lines $ inp
    list = (\(a, b) -> ((a, b),) <$> map' M.!? (d a m, d b m)) `mapMaybe` [(a, b) | a <- [U, D, L, R], b <- otherDirs a]

dirs' :: String -> M.Map (Dir, Dir) Int
dirs' inp = M.fromList list
  where
    dots :: String -> Coord -> [Coord]
    dots ('\n' : xs) (_, j) = dots xs (0, j + 1)
    dots ('.' : xs) (i, j) = (i, j) : dots xs (i + 1, j)
    dots (_ : xs) (i, j) = dots xs (i + 1, j)
    dots _ _ = []
    points :: S.Set Coord
    points = S.fromList $ dots inp (0, 0)
    connections coord = (1,) <$> (`S.member` points) `filter` (($+ coord) <$> directions)
    m = (`div` 2) . length . lines $ inp
    list = (\(a, b) -> ((a, b),) <$> dijkstra connections (d a (traceShow m m)) (d b m)) `mapMaybe` [(a, b) | a <- [U, D, L, R], b <- otherDirs a]

parseMap :: Parser (Char, String, Map)
parseMap = (,,) <$> name <*> fullLine <* string "\n\n" <*> (dirs' <$> fullLine)
  where
    name = string "Room \"" *> item <* string "\":\n\n"
    fullLine = star $ checkStr (not . isDouble) >> item

parseDay :: String -> Day
parseDay = runParser (delimitered "\n\n" parseMap)

-- Part 2
part1 x = traced <$> x
  where
    traced (c, p, _) = trace ("Room " ++ show c ++ ": \n" ++ (letter <$> (p ++ "\n\n"))) 0
    signs = foldl letterToSign M.empty x
    letterToSign m (c, _, y) = M.insert c (dirsToSign $ S.toList $ ks y) m
    ks y = S.fromList $ rightSide <$> M.keys y
    rightSide (a, b)
      | a > b = (a, b)
      | otherwise = (b, a)
    letter p = (signs M.!? p) ?: p

-- Part 2
part2 :: Day -> Int
part2 _ = 2026
