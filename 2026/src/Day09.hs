{-# LANGUAGE TupleSections #-}

module Day09 (parseDay, part1, part2) where

import qualified Data.Map as M
import Data.Maybe (mapMaybe)

type Coord = (Int, Int)

($+) :: Coord -> Coord -> Coord
(x1, y1) $+ (x2, y2) = (x1 + x2, y1 + y2)

infixr 8 $+

($-) :: Coord -> Coord -> Coord
(x1, y1) $- (x2, y2) = (x1 - x2, y1 - y2)

infixr 8 $-

type Map = M.Map Coord Char

type Day = (Map, Int, Int)

topC :: Coord
topC = (0, -1)

tops :: String
tops = ".|F7"

leftC :: Coord
leftC = (-1, 0)

lefts :: String
lefts = ".-FL"

rightC :: Coord
rightC = (1, 0)

rights :: String
rights = ".-J7"

botC :: Coord
botC = (0, 1)

bots :: String
bots = ".|JL"

connected :: Maybe Char -> [Char] -> Bool
connected (Just x) sides = x `elem` sides
connected Nothing _ = False

findConnection :: Coord -> Map -> Map
findConnection coord m
  | m M.!? coord == Just '#' = m
findConnection coord m = applySides coord sides' $ applySides coord sides m
  where
    sides = uncurry c <$> [((0, -1), tops), ((-1, 0), lefts), ((0, 1), bots), ((1, 0), rights)]
    sides' = uncurry c <$> [((0, -1), tail tops), ((-1, 0), tail lefts), ((0, 1), tail bots), ((1, 0), tail rights)]
    c dc = connected (m M.!? (dc $+ coord))

checkc = [(topC, bots, tops), (botC, tops, bots), (leftC, rights, lefts), (rightC, lefts, rights)]

allAllowed :: Map -> Coord -> [Char]
allAllowed m c = allowed m c `filter` "-|JLF7"

allowed :: Map -> Coord -> Char -> Bool
allowed m at c = all actualCheck checkc
  where
    actualCheck (delta, first, second) = case m M.!? (at $+ delta) of
      Nothing -> (c `elem` first) == False
      Just '.' -> True
      Just x -> (c `elem` first) == (x `elem` second)

applySides :: Coord -> [Bool] -> Map -> Map
applySides coord [True, True, False, False] = M.insert coord 'J'
applySides coord [True, False, True, False] = M.insert coord '|'
applySides coord [True, False, False, True] = M.insert coord 'L'
applySides coord [False, True, True, False] = M.insert coord '7'
applySides coord [False, True, False, True] = M.insert coord '-'
applySides coord [False, False, True, True] = M.insert coord 'F'
applySides _ _ = id

findConnections :: [[Coord]] -> Map -> Map
findConnections xs m = foldr fc m xs
  where
    fc cs m' = foldr findConnection m' cs

findAllConnections :: [[Coord]] -> Map -> Map
findAllConnections cs m
  | next == m = m
  | otherwise = findAllConnections cs next
  where
    next = findConnections cs m

--  Parsing
parseDay :: String -> Day -- adjust type per puzzle
parseDay x = (line x (0, 0), width, height)
  where
    ls = lines x
    width = length $ head ls
    height = length ls
    line [] _ = M.empty
    line ('\n' : xs) (_, j) = line xs (0, j + 1)
    line (found : xs) (i, j) = M.insert (i, j) found $ line xs (i + 1, j)

p :: [[Coord]] -> Map -> String
p coords m = unlines $ l <$> coords
  where
    l :: [Coord] -> String
    l cs = (m M.!) <$> cs

cost :: Coord -> Char -> Int
cost x '|' = 2 * coordCost x
cost x '-' = 3 * coordCost x
cost x 'F' = 5 * coordCost x
cost x '7' = 7 * coordCost x
cost x 'L' = 11 * coordCost x
cost x 'J' = 13 * coordCost x
cost _ _ = 0

coordCost :: (Num a) => (a, a) -> a
coordCost (x, y) = 1 + y + 1000 * x

-- Part 1
part1 :: (Map, Int, Int) -> Int
part1 (m, w, h) = c
  where
    c = sum $ uncurry cost <$> M.toList m'
    m' = findAllConnections coords m
    coords = [[(j, i) | j <- [0 .. w - 1]] | i <- [0 .. h - 1]]

connects :: Char -> Maybe (Coord, Coord)
connects '-' = Just ((1, 0), (-1, 0))
connects 'J' = Just ((-1, 0), (0, -1))
connects '|' = Just ((0, -1), (0, 1))
connects 'L' = Just ((0, -1), (1, 0))
connects '7' = Just ((-1, 0), (0, 1))
connects 'F' = Just ((1, 0), (0, 1))
connects _ = Nothing

nextD :: Coord -> Char -> Maybe Coord
nextD x c = connects c >>= f
  where
    f (a, b)
      | a == x = Just b
      | b == x = Just a
      | otherwise = Nothing

t :: Coord -> Coord -> Map -> Maybe (Coord, Coord)
t from to m = m M.!? to >>= actualTravel
  where
    actualTravel '.' = Just (from, to)
    actualTravel c = (nextD dx c) >>= travelInDir m
    travelInDir m' newDelta = t to (newDelta $+ to) m'
    dx = from $- to

startT :: Map -> Coord -> Coord -> Maybe ((Coord, Coord), (Coord, Coord))
startT m from delta = m M.!? (from $+ delta) >>= move
  where
    move '#' = Nothing
    move _ = ((from, delta),) <$> t from (from $+ delta) m

mNeigh :: Map -> ((Coord, Coord), (Coord, Coord)) -> Maybe (Coord, Coord)
mNeigh m ((s, d), (_, t))
  | m M.!? (s $+ d) == Just '.' = Nothing
  | otherwise = neighs s t

neighs :: Coord -> Coord -> Maybe (Coord, Coord)
neighs a b
  | abs x + abs y == 1 = Just (a, b)
  | otherwise = Nothing
  where
    (x, y) = a $- b

findCorrectInsert :: (Coord, [Char], Coord, [Char]) -> Maybe Char
findCorrectInsert (from, [a, b], to, _) = connects a >>= try
  where
    try (d1, d2)
      | to == (d1 $+ from) || to == (d2 $+ from) = connects b >>= try'
      | otherwise = Just a
    try' (d1, d2)
      | to == (d1 $+ from) || to == (d2 $+ from) = Nothing
      | otherwise = Just b
findCorrectInsert _ = Nothing

insertGood :: Map -> (Coord, [Char], Coord, [Char]) -> Map
insertGood m x@(at, _, _, _) = case findCorrectInsert x of
  (Just c) -> M.insert at c m
  _ -> m

applyAllNeighs :: Map -> Map
applyAllNeighs m = foldl insertGood m sidedOptions
  where
    dots = fst <$> ((== '.') . snd) `filter` M.toList m
    connections = (\x -> mapMaybe (startT m x) [topC, botC, leftC, rightC]) `concatMap` dots
    sided = mNeigh m `mapMaybe` connections
    sidedOptions = (\(a, b) -> (a, allAllowed m a, b, allAllowed m b)) <$> sided

iteration :: [[Coord]] -> Map -> Map
iteration coords m
  | m == m' = m
  | otherwise = iteration coords m'
  where
    m' = findAllConnections coords $ applyAllNeighs m

part2 (m, w, h) = sum $ uncurry cost <$> M.toList m'
  where
    m' = iteration coords m
    coords = [[(j, i) | j <- [0 .. w - 1]] | i <- [0 .. h - 1]]
