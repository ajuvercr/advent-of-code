module Day05 (parse, part1, part2) where

import qualified Control.Monad.State as St
import Control.Applicative ((<|>))
import Data.Functor (($>))
import qualified Data.Set as Set
import NanoParsec (char, number, runParser, star, string)

data Operation = Append Int | Mul Int | Div Int | Move Int Int | Oct | Bksp deriving (Show)

type State a = St.State (Set.Set Int) a
type Day = [Operation]

intToList :: Int -> [Int]
intToList 0 = []
intToList x = r : intToList q
  where
    (q, r) = x `quotRem` 10

listToInt :: [Int] -> Int
listToInt [] = 0
listToInt (x : xs) = x + 10 * listToInt xs

oct :: Int -> Int
oct 0 = 0
oct x = r + 10 * (oct q)
  where
    (q, r) = x `quotRem` 8

-- Parsing
parse :: String -> Day -- adjust type per puzzle
parse = runParser parser
  where
    parseAppend = Append <$> number
    parseMul = Mul <$> (char '*' *> number)
    parseDiv = Div <$> (char '/' *> number)
    parseMove = Move <$> number <*> (string "->" *> number)
    parseOct = string "oct" $> Oct
    parseBksp = string "bksp" $> Bksp
    parseItem = char '[' *> (parseMove <|> parseAppend <|> parseMul <|> parseDiv <|> parseOct <|> parseBksp) <* char ']'
    parser = star (parseItem <* star (char ' '))

apply :: Operation -> Int -> Int
apply (Append x) y = y * 10 + x
apply (Mul x) y = x * y
apply (Div x) y = y `div` x
apply (Move 0 x') 0 = x'
apply (Move x x') y = listToInt $ change <$> intToList y
  where
    change z
      | z == x = x'
      | otherwise = z
apply Oct y = oct y
apply Bksp 0 = 0
apply Bksp y = listToInt . tail $ intToList y

applyAll :: Day -> Int -> Set.Set Int -> Set.Set Int
applyAll inss start acc = foldl addOne acc inss
  where
    addOne s ins = Set.insert (apply ins start) s

applyOnce :: Day -> Set.Set Int -> Set.Set Int
applyOnce day s = foldr (applyAll day) s s

getDones :: Day -> [Int] -> State ()
getDones _ [] = pure ()
getDones day (x:xs) = (xs ++) <$> getNewTodo day x >>= getDones day

getNewTodo :: Day -> Int -> State [Int]
getNewTodo [] _ =  pure []
getNewTodo (x:xs) i 
  | next > 9999 = getNewTodo xs i
  | otherwise = do 
      s <- St.get
      let isMember = Set.member next s
      St.modify (Set.insert next)
      case isMember of
        True -> getNewTodo xs i
        False -> (next:) <$> getNewTodo xs i
    where
        next = apply x i

-- Part 1
-- too low 15445
-- too high 25517
part1 :: Day -> Int
part1 ops = sum s
  where
    f = applyOnce ops
    s = (f . f . f) $ Set.singleton 0

-- Part 2
part2 :: Day -> Int
part2 ops = sum $ St.execState (getDones ops [0]) (Set.singleton 0)
