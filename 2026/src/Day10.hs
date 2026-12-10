{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

module Day10 (parseDay, part1, part2) where

import qualified Control.Applicative as Set
import qualified Control.Lens as M
import Control.Monad.RWS (gets)
import qualified Control.Monad.State as St
import Data.Functor (($>))
import qualified Data.Map as M
import qualified Data.Set as S
import Debug.Trace (traceShow)
import Utils (traceOutput)

type Coord = (Int, Int)

type State a = St.State (M.Map Coord Int) a

data Loc = Crystal | Safe deriving (Show, Eq)

type Map = M.Map Coord Loc

type Day = [([Coord], Map)]

insertSet :: (Ord a) => a -> [a] -> [a]
insertSet = insertSetBy compare

insertSetBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertSetBy cmp = loop
  where
    loop x [] = [x]
    loop x (y : ys) = case cmp x y of
      LT -> x : y : ys
      EQ -> x : ys
      GT -> y : loop x ys

($+) :: Coord -> Coord -> Coord
(x1, y1) $+ (x2, y2) = (x1 + x2, y1 + y2)

infixr 8 $+

($-) :: Coord -> Coord -> Coord
(x1, y1) $- (x2, y2) = (x1 - x2, y1 - y2)

infixr 8 $-

deltas = [(1, 0), (-1, 0), (0, 1), (0, -1)]

split :: (a -> Bool) -> [a] -> [[a]]
split f [] = [[]]
split f (x : xs) | f x = [] : split f xs
split f (x : xs) | y : ys <- split f xs = (x : y) : ys

parseDay :: String -> Day -- adjust type per puzzle
parseDay inp = parseSection ([], M.empty) (0, 0) <$> l
  where
    l = split (== "") $ lines inp
    parseSection :: ([Coord], Map) -> Coord -> [String] -> ([Coord], Map)
    parseSection s _ [] = s
    parseSection s (_, j) ([] : xs) = parseSection s (0, j + 1) xs
    parseSection (bots, m) (i, j) ((c : cs) : xs) = parseSection (bots' c) (i + 1, j) (cs : xs)
      where
        bots' '#' = (bots, M.insert (i, j) Crystal m)
        bots' 'S' = (bots, M.insert (i, j) Safe m)
        bots' '@' = ((i, j) : bots, m)
        bots' _ = (bots, m)

dijkstra :: (Ord a) => (a -> Int) -> (a -> [(Int, a)]) -> (a -> Bool) -> a -> (Int, a)
dijkstra e n atEnd at = St.evalState (dijkstra' e n atEnd [(0, 0, at)]) S.empty

dijkstra' :: (Ord a) => (a -> Int) -> (a -> [(Int, a)]) -> (a -> Bool) -> [(Int, Int, a)] -> St.State (S.Set a) (Int, a)
dijkstra' _ _ _ [] = error "nooooo"
dijkstra' e neighs atEnd ((_, cost, at) : xs)
  | atEnd at = pure (cost, at)
  | otherwise = St.gets (S.member at) >>= next
  where
    next True = dijkstra' e neighs atEnd xs
    next False = St.modify (S.insert at) >> dijkstra' e neighs atEnd xs'
    xs' = foldr insertSet xs newItems
    newItems = addCost <$> neighs at
    addCost (x, a) = (x + cost + e a, x + cost, a)

findMoves :: Map -> Coord -> Coord -> Coord
findMoves m at delta
  | m M.!? (at $+ delta) == Just Crystal = at
  | otherwise = delta $+ at

runRobot :: Map -> Coord -> (Int, Coord)
runRobot m start = dijkstra (const 0) n atEnd start
  where
    n x = (1,) . findMoves m x <$> deltas
    atEnd x = m M.!? x == Just Safe

moveRobots :: Map -> [Coord] -> [[Coord]]
moveRobots m x = move <$> deltas
  where
    move delta = flip (findMoves m) delta <$> x

runRobots :: Map -> [Coord] -> Int
runRobots m xs = fst $ dijkstra eval (map (traceShow targets (1,)) . moveRobots m) atEnd xs
  where
    atEnd :: [Coord] -> Bool
    atEnd = all ((== Just Safe) . (m M.!?))
    targets = snd . runRobot m <$> xs
    eval xs = maximum $ (counts M.!) <$> xs
    counts = countsMap m
    v (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

runToSafe :: Map -> [Coord] -> State [Coord]
runToSafe _ [] = pure []
runToSafe m ats = mapM run ats >>= runToSafe m . concat
  where
    run :: Coord -> State [Coord]
    run coord = St.gets (M.!? coord) >>= alreadyFound coord
    alreadyFound _ Nothing = pure []
    alreadyFound coord (Just c) = concat <$> mapM (tryAt coord c) deltas
    tryAt :: Coord -> Int -> Coord -> State [Coord]
    tryAt at c delta
      | m M.!? (delta $+ at) == Just Crystal = pure []
      | otherwise = insertIfNotExist c (delta $+ at)
    insertIfNotExist :: Int -> Coord -> State [Coord]
    insertIfNotExist c coord = St.gets (M.member coord) >>= insertIfNotExist' c coord
    insertIfNotExist' :: Int -> Coord -> Bool -> State [Coord]
    insertIfNotExist' _ _ True = pure []
    insertIfNotExist' c coord False = St.modify (M.insert coord (c + 1)) $> [coord]

countsMap :: Map -> M.Map Coord Int
countsMap m = St.execState (runToSafe m starts) (M.fromList $ (,0) <$> starts)
  where
    starts = fst <$> (((== Safe) . snd) `filter` M.toList m)

forMap ([], _) = 0
forMap (bots, m) = sum $ (counts M.!) <$> bots
  where
    counts = countsMap m

forMap' (bots, m) = traceOutput "Output" (runRobots m) bots

part1 day = product (forMap <$> day)

part2 day = (xs, product xs)
  where
    xs = forMap' <$> day
