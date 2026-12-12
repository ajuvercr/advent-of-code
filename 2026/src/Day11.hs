module Day11 (parseDay, part1, part2) where

import Control.Applicative ((<|>))
import Data.Functor (($>))
import Data.List (sort)
import NanoParsec (char, delimitered, item, number, runParser, string)

data Term = Acc | Num Int

type Thing = (Term, Char, Term)

type Part = (Thing, Maybe Thing)

type Day = [Part]

parseDay :: String -> Day -- adjust type per puzzle
parseDay = runParser parser
  where
    parser = delimitered "\n" parseLine
    parseLine = (,) <$> (string "acc = " >> parseThing) <*> (parseFilter <|> pure Nothing)
    parseTerm = (string "acc" $> Acc) <|> (Num <$> number)
    parseChar = char ' ' *> item <* char ' '
    parseThing = (,,) <$> parseTerm <*> parseChar <*> parseTerm
    parseFilter = string " if " >> (Just <$> parseThing)

evalTerm :: Int -> Term -> Int
evalTerm _ (Num x) = x
evalTerm acc Acc = acc

evalThingBool :: Int -> Thing -> Bool
evalThingBool acc (a, '<', b) = evalTerm acc a < evalTerm acc b
evalThingBool acc (a, '>', b) = evalTerm acc a > evalTerm acc b
evalThingBool _ _ = error "illegal bool"

evalThingInt :: Int -> (Term, Char, Term) -> Int
evalThingInt acc (a, '+', b) = evalTerm acc a + evalTerm acc b
evalThingInt acc (a, '-', b) = evalTerm acc a - evalTerm acc b
evalThingInt _ _ = error "illegal int"

evalThingInt' :: Int -> (Term, Char, Term) -> Int
evalThingInt' acc (Acc, '+', b) = evalThingInt acc (Acc, '-', b)
evalThingInt' acc (a, '+', Acc) = evalThingInt acc (Acc, '-', a)
evalThingInt' acc (a, '-', Acc) = evalThingInt acc (a, '-', Acc)
evalThingInt' acc (Acc, '-', b) = evalThingInt acc (b, '+', Acc)
evalThingInt' _ _ = error "illegal int"

apply :: Int -> Part -> Int
apply acc (n, Nothing) = evalThingInt acc n
apply acc (n, Just f)
  | evalThingBool acc f = evalThingInt acc n
  | otherwise = acc

type Range = (Int, Int)

filterInsideRange :: Range -> (Term, Char, Term) -> [Range]
filterInsideRange (start, end) (Acc, '<', Num f)
  | start < f = [(start, min end (f - 1))]
  | otherwise = []
filterInsideRange (start, end) (Acc, '>', Num f)
  | end > f = [(max start (f + 1), end)]
  | otherwise = []
filterInsideRange _ _ = error "invalid filter"

filterOutsideRange :: Range -> (Term, Char, Term) -> [Range]
filterOutsideRange r (Acc, '<', Num f) = filterInsideRange r (Acc, '>', Num (f - 1))
filterOutsideRange r (Acc, '>', Num f) = filterInsideRange r (Acc, '<', Num (f + 1))
filterOutsideRange _ _ = error "invalid filter"

reflip :: Range -> Range
reflip (a, b)
  | a < b = (a, b)
  | otherwise = (b, a)

apply' :: Range -> Part -> [Range]
apply' (start, end) (n, Nothing) = [reflip (evalThingInt' start n, evalThingInt' end n)]
apply' (start, end) (n, Just f) = filterInsideRange (ns, ne) f ++ filterOutsideRange (start, end) f
  where
    (ns, ne) = reflip (evalThingInt' start n, evalThingInt' end n)

part1 :: Day -> Int
part1 = foldl apply 2026

combineRanges :: [Range] -> [Range]
combineRanges inp = combineRanges' xs'
  where
    xs' = sort inp
    combineRanges' ((s1, e1) : (s2, e2) : xs)
      | s2 <= e1 + 1 = combineRanges' ((s1, max e1 e2) : xs)
      | otherwise = (s1, e1) : combineRanges' ((s2, e2) : xs)
    combineRanges' [] = []
    combineRanges' [x] = [x]

-- (2026, 2030) (2030, 2035)

-- Part 2
-- part2 :: Day -> Int
part2 :: [Part] -> Int
part2 day = sum $ size <$> s
  where
    s = foldl ap [(2026, 2026)] day'
    ap ns part = combineRanges $ concatMap (`apply'` part) ns
    day' = reverse day
    size (start, end) = 1 + end - start
