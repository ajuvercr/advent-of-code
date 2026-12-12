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
import Debug.Trace (trace, traceShow)
import NanoParsec (Parser, delimitered, number, runParser, str, string)
import Utils (traceInput, traceOutput)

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
-- part1 :: [Part] -> (Int, Coord)
part1 xs = (length locs, locs M.!? "SHOVEL")
  where
    locs = St.evalState (applyAll M.empty) xs

rotate :: Part -> [Part]
rotate (id', Between from to) = [(to, BetweenInv id' from), (from, BetweenInv id' to), (id', Between to from)]
rotate (id', Delta (dx, dy) to) = [(to, Delta (-dx, -dy) id')]
rotate _ = []

fancyInbetween :: [Part] -> Part -> [((String, String), Part)]
fancyInbetween parts (id1, Between a b) = isFound `mapMaybe` parts
  where
    isFound (id2, Between a' b')
      | (Between a b) == (Between b' a') = Just ((id1, id2), (id1, Between a b))
      | (id1, Between a b) == (id2, Between a' b') = Nothing
      -- if two things are the same, the third one is as well
      | S.fromList [id1, b] == S.fromList [id2, b'] = Just ((a, a'), (id1, Between a b))
      | S.fromList [id1, b] == S.fromList [id2, a'] = Just ((a, b'), (id1, Between a b))
      | S.fromList [id1, a] == S.fromList [id2, b'] = Just ((b, a'), (id1, Between a b))
      | S.fromList [id1, a] == S.fromList [id2, a'] = Just ((b, b'), (id1, Between a b))
      | otherwise = Nothing
    isFound _ = Nothing
fancyInbetween _ _ = []

parts :: Part -> [String]
parts (a, At _) = [a]
parts (a, Delta _ b) = [a, b]
parts (a, Between b c) = [a, b, c]
parts (a, BetweenInv b c) = [a, b, c]

fancyInbetweens :: [Part] -> [((String, String), Part)]
fancyInbetweens x = fancyInbetween x `concatMap` x

firstJust :: (t -> Maybe a) -> [t] -> Maybe a
firstJust _ [] = Nothing
firstJust f' (x : xs) = f' x <|> firstJust f' xs

getSameBuilding :: Day -> [((String, String), Part)]
getSameBuilding days = filterOne `mapMaybe` days
  where
    filterOne day = firstJust (f day) days
    f (id'', Delta d a) (id', Delta d2 b)
      | d == d2 && id' == id'' = Just ((a, b), (id'', Delta d a))
    f (id'', loc) (id', loc')
      | id'' == id' = Nothing
      | loc == loc' = Just ((id'', id'), (id'', loc))
      | otherwise = Nothing

findBetween :: Day -> Loc -> Maybe String
findBetween xs (Between a b) = toOutput found
  where
    isGood (Between c d) = (a == c && b == d) || (a == d && b == c)
    isGood _ = False
    found = (isGood . snd) `filter` xs
    toOutput ((f, _) : _) = Just f
    toOutput [] = Nothing
findBetween _ _ = Nothing

getSquare :: Day -> [((String, String), Part)]
getSquare day = uncurry getSquare' `concatMap` [(a, b) | a <- day, b <- day]
  where
    getSquare' :: Part -> Part -> [((String, String), Part)]
    getSquare' (id1, Between a b) (id2, Between c d) = getCenter center newBetween
      where
        center = (\x -> traceShow ("center", x) x) <$> findBetween day (Between id1 id2)
        newBetween = (newBetween' <|> newBetween'') >>= traceInput "newBetween" (findBetween day)
        newBetween'' = Between <$> findBetween day (Between a c) <*> findBetween day (Between b d)
        newBetween' = Between <$> findBetween day (Between a d) <*> findBetween day (Between b c)
    getSquare' _ _ = []
    getCenter (Just x) (Just y) = [(traceShow ("squarey", x, y) (x, y), ("", At (0, 0)))]
    getCenter _ _ = []

getIsSelf :: Day -> [((String, String), Part)]
getIsSelf x = f `mapMaybe` x
  where
    f (i, Between x y)
      | i == x = Just ((i, y), (i, Between x y))
      | i == y = Just ((i, x), (i, Between x y))
    f (i, Delta (0, 0) x) = Just ((i, x), (i, Delta (0, 0) x))
    f _ = Nothing

firstIs :: [a -> Maybe b] -> a -> Maybe b
firstIs [] _ = Nothing
firstIs (x : xs) a = x a <|> firstIs xs a

getNextEq :: [(String, String)] -> St.State Day (Maybe (String, String))
getNextEq done = St.gets items >>= apply
  where
    items st = (isAllowed . fst) `filter` concat [getSameBuilding st, getIsSelf st, fancyInbetweens st, getSquare st]
    isAllowed e = e `notElem` done
    apply :: [((String, String), Part)] -> St.State Day (Maybe (String, String))
    apply ((out, toDelete) : _) = pure $ Just out
    -- where
    --   o = St.modify (delete toDelete) $> Just out
    apply [] = pure Nothing

eqs :: [(String, String)] -> St.State Day [(String, String)]
eqs done = getNextEq done >>= apply
  where
    apply :: Maybe (String, String) -> St.State Day [(String, String)]
    apply Nothing = pure done
    apply (Just (from, to)) = St.modify (\x -> applyEq x from to) >> eqs ((from, to) : done)

findEq :: [(String, String)] -> S.Set String -> S.Set String
findEq xs z
  | newSet == z = z
  | otherwise = findEq xs newSet
  where
    newFst = ((`S.member` z) . fst) `filter` xs
    newSnd = ((`S.member` z) . snd) `filter` xs
    newSet = foldr S.insert z ((snd <$> newFst) ++ (fst <$> newSnd))

printPart :: Part -> String
printPart (id', At (x, y)) = id' ++ " is at " ++ show x ++ "," ++ show y
printPart (id', Between x y)
  | x < y = id' ++ " is between " ++ x ++ " and " ++ y
  | otherwise = id' ++ " is between " ++ y ++ " and " ++ x
printPart (id', Delta (x, y) z) = id' ++ " is " ++ show x ++ "," ++ show y ++ " from " ++ z
printPart _ = error "invalid part"

findParallels :: Day -> Day
findParallels day = day ++ newOnces
  where
    newOnces = uncurry try `mapMaybe` [(a, b) | a <- day, b <- day]
    try (m1, Between a1 b1) (m2, Between a2 b2) = (\x -> (m1, Delta x m2)) <$> (z (a1, a2) (b1, b2) <|> z (a1, b2) (b1, a2))
      where
        z a b = do
          first <- uncurry findDelta a
          second <- uncurry findDelta b
          try' first second
    try _ _ = Nothing

    try' :: Coord -> Coord -> Maybe Coord
    try' a b
      | a == b = Just a
      | otherwise = Nothing

    findDelta :: String -> String -> Maybe Coord
    findDelta a b = firstJust (findDelta' a b) day
    findDelta' a b (a1, Delta x b1)
      | (a == a1) && (b == b1) = Just x
      | (a == b1) && (a == b1) = Just (-1 * fst x, -1 * snd x)
      | otherwise = Nothing
    findDelta' _ _ _ = Nothing

-- Part 2
-- wrong 13124,9395
-- wrong 13093,10241
-- 13766,10475
part2 xs = (length locs, length s, length $ S.fromList eq, found)
  where
    xs' = traced ++ concatMap rotate traced
    (eq, xs'') = St.runState (eqs []) xs
    traced = findParallels xs''
    (locs, s) = St.runState (applyAll M.empty) xs'
    xss = S.toList $ findEq eq (S.singleton "X")
    found = mapMaybe (locs M.!?) xss

-- tarced =
