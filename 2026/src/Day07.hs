{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day07 (parseDay, part1, part2) where

import Control.Applicative ((<|>))
import qualified Control.Monad.State as St
import Data.Functor (($>))
import Data.List (delete, find, sort)
import qualified Data.Map as M
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as S
import Debug.Trace (traceShow)
import NanoParsec (Parser, delimitered, number, runParser, str, string)
import Utils (traceInput)

type Coord = (Int, Int)

data Loc
  = At Coord
  | Delta Coord String
  | Between String String
  | BetweenInv String String
  deriving (Show, Eq, Ord)

type Part = (String, Loc)

type Day = [Part]

type Locs = M.Map String Coord

applyEq :: Day -> String -> String -> Day
applyEq [] _ _ = []
applyEq (x : xs) from to = transform x : applyEq xs from to
  where
    f id'
      | id' == from = to
      | otherwise = id'
    transform (x', At y) = (f x', At y)
    transform (x', Delta y z) = (f x', Delta y (f z))
    transform (x', Between y z) = (f x', Between (f y) (f z))
    transform (x', BetweenInv y z) = (f x', Between (f y) (f z))

-- Parsing
parseDay :: String -> Day
parseDay = runParser $ delimitered "\n" line
  where
    parseCoord :: Parser Coord
    parseCoord = (,) <$> (number <* string ",") <*> number
    parseAt = At <$> (string " is at " >> parseCoord)
    parseTo = Delta <$> (string " is " >> parseCoord) <*> (string " from " >> str)
    parseBetween = Between <$> (string " is between " >> str) <*> (string " and " >> str)
    line = (,) <$> str <*> (parseAt <|> parseBetween <|> parseTo)

hasConstraints :: Locs -> Loc -> Bool
hasConstraints _ (At _) = True
hasConstraints locs (Delta _ from) = M.member from locs
hasConstraints locs (Between to from) = M.member from locs && M.member to locs
hasConstraints locs (BetweenInv to from) = M.member from locs && M.member to locs

getNext :: Locs -> St.State Day (Maybe Part)
getNext locs = do
  s <- St.get
  let filtered = filter (hasConstraints locs . snd) s
  case filtered of
    (x : _) -> St.modify (f x) $> Just x
    _ -> return Nothing
  where
    f :: Part -> (Day -> Day)
    f (x, _) = (((/= x) . fst) `filter`)

applyNext :: Locs -> Part -> Locs
applyNext locs (id', At coord) = M.insert id' coord locs
applyNext locs (id', Delta (dx, dy) from) = M.insert id' newCoord locs
  where
    (x, y) = locs M.! from
    newCoord = (x + dx, y + dy)
-- new = (x + y) / 2
applyNext locs (id', Between from to) = M.insert id' newCoord locs
  where
    (x, y) = locs M.! from
    (x', y') = locs M.! to
    newCoord = ((x + x') `div` 2, (y + y') `div` 2)
-- 2 * new = (x + y)
applyNext locs (id', BetweenInv middle to) = M.insert id' newCoord locs
  where
    (x, y) = locs M.! middle
    (x', y') = locs M.! to
    newCoord = (2 * x - x', 2 * y - y')

applyNext' :: Locs -> Part -> Locs
applyNext' locs (id', p)
  | isNothing present = nextApply
  | present == nextApply M.!? id' = nextApply
  | otherwise = traceShow (present, nextApply M.!? id', (id', p)) nextApply
  where
    present = locs M.!? id'
    nextApply = applyNext locs (id', p)

applyAll :: Locs -> St.State Day Locs
applyAll locs = do
  next <- getNext locs
  case next of
    Nothing -> return locs
    Just next' -> applyAll (applyNext' locs next')

-- Part n1
part1 :: [Part] -> (Int, Coord)
part1 xs = (length locs, locs M.! "SHOVEL")
  where
    locs = St.evalState (applyAll M.empty) xs

rotate :: Part -> [Part]
rotate (id', Between from to) = [(to, BetweenInv id' from), (from, BetweenInv id' to), (id', Between to from)]
rotate (id', Delta (dx, dy) to) = [(to, Delta (-dx, -dy) id')]
rotate _ = []

fancyInbetween :: [Part] -> Part -> Maybe ((String, String), Part)
fancyInbetween parts (id1, Between a b) = firstJust isFound parts
  where
    isFound (id2, Between a' b')
      | (id1, Between a b) == (id2, Between a' b') = Nothing
      | S.fromList [id1, b] == S.fromList [id2, b'] = Just ((a, a'), (id1, Between a b))
      | S.fromList [id1, b] == S.fromList [id2, a'] = Just ((a, b'), (id1, Between a b))
      | S.fromList [id1, a] == S.fromList [id2, b'] = Just ((b, a'), (id1, Between a b))
      | S.fromList [id1, a] == S.fromList [id2, a'] = Just ((b, b'), (id1, Between a b))
      | otherwise = Nothing
    isFound _ = Nothing
fancyInbetween _ _ = Nothing

fancyInbetweens :: [Part] -> Maybe ((String, String), Part)
fancyInbetweens x = firstJust (fancyInbetween x) x

firstJust :: (t -> Maybe a) -> [t] -> Maybe a
firstJust _ [] = Nothing
firstJust f' (x : xs) = f' x <|> firstJust f' xs

getSameBuilding :: Day -> Maybe ((String, String), Part)
getSameBuilding days = firstJust filterOne days
  where
    filterOne day = firstJust (f day) days
    f _ ("X", _) = Nothing
    f (id'', Between a b) (id', Between a' b')
      | a == b' || b == a' = Just ((id'', id'), (id'', Between a b))
    f (id'', loc) (id', loc')
      | id'' == id' = Nothing
      | loc == loc' = Just ((id'', id'), (id'', loc))
      | otherwise = Nothing

getIsSelf :: Day -> Maybe ((String, String), Part)
getIsSelf = firstJust f
  where
    f (i, Between x y)
      | i == x = Just ((i, y), (i, Between x y))
      | i == y = Just ((i, x), (i, Between x y))
    f (i, Delta (0, 0) x) = Just ((i, x), (i, Delta (0, 0) x))
    f _ = Nothing

firstIs :: [a -> Maybe b] -> a -> Maybe b
firstIs [] _ = Nothing
firstIs (x : xs) a = x a <|> firstIs xs a

getNextEq :: St.State Day (Maybe (String, String))
getNextEq = St.gets (firstIs [getSameBuilding, getIsSelf, fancyInbetweens]) >>= apply
  where
    apply :: Maybe ((String, String), Part) -> St.State Day (Maybe (String, String))
    apply (Just (out, toDelete)) = o
      where
        o = St.modify (delete toDelete) $> Just out
    apply Nothing = pure Nothing

eqs :: St.State Day [(String, String)]
eqs = getNextEq >>= apply
  where
    apply :: Maybe (String, String) -> St.State Day [(String, String)]
    apply Nothing = pure []
    apply (Just (from, to)) = ((from, to) :) <$> (St.modify (\x -> applyEq x from to) >> eqs)

sortXLast :: Day -> Day
sortXLast xs = notXs ++ isX
  where
    partition p xs' = (filter p xs, filter (not . p) xs')
    (isX, notXs) = partition ((== "X") . fst) xs

findEq :: [(String, String)] -> S.Set String -> S.Set String
findEq xs z
  | newSet == z = z
  | otherwise = findEq xs newSet
  where
    newFst = ((`S.member` z) . fst) `filter` xs
    newSnd = ((`S.member` z) . snd) `filter` xs
    newSet = foldr S.insert z ((snd <$> newFst) ++ (fst <$> newSnd))

-- Part 2
-- wrong 13124,9395
-- wrong 13093,10241
part2 xs = (length locs, length s, length $ S.fromList eq, found)
  where
    (locs, s) = St.runState (applyAll M.empty) xs''
    xs' = sortXLast $ xs ++ concatMap rotate xs
    (eq, xs'') = St.runState eqs xs'
    xss = S.toList $ findEq eq (S.singleton "X")
    found = mapMaybe (locs M.!?) xss
