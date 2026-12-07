module Day06 (parseDay, part1, part2) where

import qualified Control.Monad.State as St
import Data.Functor (($>))
import Data.List (transpose)
import qualified Data.Map as M
import NanoParsec (char, delimitered, number, runParser)

parseDay :: String -> M.Map Int [Int]
parseDay st = normal
  where
    parseLight = (,) <$> number <* char '-' <*> delimitered "," number
    parseLights = delimitered "\n" parseLight
    normal = M.fromList $ runParser parseLights st

enhanceMap :: M.Map Int [Int] -> M.Map Int [Int]
enhanceMap map' = foldl addEls map' $ M.toList map'
  where
    addEl v map'' k = M.insertWith (++) k [v] map''
    addEls :: M.Map Int [Int] -> (Int, [Int]) -> M.Map Int [Int]
    addEls map'' (k, v) = foldl (addEl k) map'' v

firstSome :: [Maybe a] -> Maybe a
firstSome [] = Nothing
firstSome (Just a : _) = Just a
firstSome (_ : xs) = firstSome xs

findTarget :: M.Map Int [Int] -> [Int] -> [Int] -> Maybe Int
findTarget neighs constraints options = firstSome allowed'
  where
    allowed' = checkAll <$> options
    checkAll x = (neighs M.!? x) >>= check' x
    check' x xs
      | all (`elem` xs) constraints = Just x
      | otherwise = Nothing

newInsight :: ([Int], [Int]) -> [Int] -> St.State (M.Map Int [Int]) [Int]
newInsight _ [] = pure []
newInsight (lt, _) [x] = do
  t <- St.get
  case findTarget t [x] lt of
    Nothing -> pure []
    Just found -> St.modify (M.delete found) $> [found]
newInsight (lt, gt) (x : y : xs) = do
  t <- St.get
  case findTarget t [x, y] gt of
    Nothing -> newInsight (lt, gt) (y : xs)
    Just found -> (found :) <$> (St.modify (M.delete found) >> newInsight (lt, gt) (y : xs))

newInsightFull :: ([Int], [Int]) -> [Int] -> St.State (M.Map Int [Int]) [Int]
newInsightFull _ [] = pure []
newInsightFull (lt, gt) (x : xs) = do
  t <- St.get
  case findTarget t [x] lt of
    Nothing -> pure []
    Just found -> (found :) <$> (St.modify (M.delete found) >> newInsight (lt, gt) (x : xs))

allInsights :: ([Int], [Int]) -> [Int] -> St.State (M.Map Int [Int]) [[Int]]
allInsights t x = do
  next <- newInsightFull t x
  case next of
    [] -> pure []
    next' -> (next :) <$> allInsights t next'

-- Part 1
part1 :: M.Map Int [Int] -> Int
part1 = getCenter . getLights

-- counts = M.fromListWith (++) $ (\(id', neighs) -> (length neighs, [id'])) <$> M.toList d'

getCenter :: [[a]] -> a
getCenter m = out
  where
    row = m !! (length m `div` 2)
    out = row !! (length row `div` 2)

getLights :: M.Map Int [Int] -> [[Int]]
getLights d = [start] : St.evalState (allInsights counts [start]) (M.delete start d')
  where
    d' = enhanceMap d
    counts = foldl addItem ([], []) $ M.toList d'
    addItem (lt, gt) (id', neighs)
      | length neighs == 4 = (lt, id' : gt)
      | otherwise = (id' : lt, gt)
    start = fst $ head $ (\x -> length (snd x) == 2) `filter` M.toList d'

toSquare :: Int -> [[Int]] -> [[Int]]
toSquare size xs
  | length xs < size = []
  | otherwise = row : toSquare size (changing' ++ keeping)
  where
    (changing, keeping) = splitAt size xs
    changing' = tail $ tail <$> changing
    row = head <$> changing

type Field = M.Map Int (Int, Int)

createField :: [[Int]] -> Field
createField = createField' (0, 0)
  where
    createField' :: (Int, Int) -> [[Int]] -> Field
    createField' _ [] = M.empty
    createField' (_, y) ([] : xs) = createField' (0, y + 1) xs
    createField' (atX, atY) ((x : xs) : ys) = M.insert x (atX, atY) $ createField' (atX + 1, atY) (xs : ys)

check :: Field -> Int -> (Int, Int) -> Bool
check field id' coord = (field M.! id') == coord

rightOrientation :: Int -> Field -> Maybe (Int, Int)
rightOrientation 3 field
  | all c checks = Just (targetX + dx, targetY + dy)
  | otherwise = Nothing
  where
    (targetX, targetY) = field M.! 7
    (x, y) = field M.! 1
    (dx, dy) = (11 - x, 20 - y)
    checks = [(1, (11, 20)), (3, (12, 20)), (2, (10, 22))]
    c (checking, (tx, ty)) = check field checking (tx - dx, ty - dy)
rightOrientation 41 field
  | all c checks = Just (targetX + dx, targetY + dy)
  | otherwise = Nothing
  where
    (targetX, targetY) = field M.! 2026
    (x, y) = field M.! 1
    (dx, dy) = (47 - x, 30 - y)
    checks = [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]
    c (checking, (tx, ty)) = check field checking (tx - dx, ty - dy)
rightOrientation _ _ = Nothing

getOptions :: [[a]] -> [[[a]]]
getOptions arr = getOptions' arr ++ getOptions' (reverse <$> arr)
  where
    getOptions' ar = [ar, arr2, arr3, arr4]
      where
        arr2 = rotateClockwise ar
        arr3 = rotateClockwise arr2
        arr4 = rotateClockwise arr3
        rotateClockwise = map reverse . transpose

-- Part 2
part2 :: M.Map Int [Int] -> Maybe (Int, Int)
part2 d = firstSome $ rightOrientation size . createField <$> options
  where
    size = if length diamond > 5 then 41 else 3
    diamond = getLights d
    square = toSquare size diamond
    options = getOptions square
