{-# LANGUAGE TupleSections #-}

module Day11 (parseDay, part1, part2) where

import Control.Applicative ((<|>))
import Data.Functor (($>))
import qualified Data.Set as S
import NanoParsec (char, delimitered, item, number, runParser, string)
import Utils (traceInput)

data Term = Acc | Num Int

type Thing = (Term, Char, Term)

type Part = (Thing, Maybe Thing)

type Day = [Part]

parseDay :: String -> Day -- adjust type per puzzle
parseDay x = runParser parser x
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

apply' :: Int -> Part -> S.Set Int
apply' acc (n, Nothing) = S.singleton $ evalThingInt' acc n
apply' acc (n, Just f@(a, _, b)) = S.fromList (stay ++ changed)
  where
    new = evalThingInt' acc n
    stay
      | not (evalThingBool acc f) = [acc]
      | otherwise = []
    changed
      | evalThingBool new f = [new]
      | otherwise = []

part1 :: Day -> Int
part1 = foldl apply 2026

-- Part 2
-- part2 :: Day -> Int
part2 day = length s
  where
    s = foldl ap (S.singleton 2026) day'
    ap set part = S.foldl (ap' part) S.empty set
    ap' part set i = S.union set $ apply' i part
    day' = reverse day
