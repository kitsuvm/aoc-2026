module Day3(main) where
import Data.Maybe (isNothing, fromMaybe)
import GHC.Float (int2Double)
import Control.Parallel.Strategies (parMap, rdeepseq)
import GHC.Arr (Array, listArray, (!), elems)

data Value = Dot | Hashtag
    deriving (Eq, Show)

type Vec2 = (Int, Int)

vec2X :: Vec2 -> Int
vec2X = fst

vec2Y :: Vec2 -> Int
vec2Y = snd

type PromiseX = (Maybe Int, Int)

newPromiseX :: PromiseX
newPromiseX = (Nothing, 0)

getFullX :: PromiseX -> Maybe Int
getFullX = fst

increasePendingX :: PromiseX -> PromiseX
increasePendingX (a, b) =
    if isNothing a
        then (a, b + 1)
        else (a, b)

completePromise :: PromiseX -> PromiseX
completePromise (_, b) = (Just b, b)

type BuildingMatrix = ([Value], PromiseX)

newBuildingMatrix :: BuildingMatrix
newBuildingMatrix = ([], newPromiseX)

getBuildingMatrixValue :: BuildingMatrix -> [Value]
getBuildingMatrixValue = fst

appendBuildingMatrixX :: BuildingMatrix -> Value -> BuildingMatrix
appendBuildingMatrixX (a, b) x = (a ++ [x], increasePendingX b)

completeBuildingMatrixX :: BuildingMatrix -> BuildingMatrix
completeBuildingMatrixX (a, b) = (a, completePromise b)

getBuildingMatrixX :: BuildingMatrix -> Maybe Int
getBuildingMatrixX (_, b) = getFullX b

calculateBuildingMatrixY :: BuildingMatrix -> Maybe Int
calculateBuildingMatrixY (a, b) = do
    w <- getFullX b
    let total = Prelude.length a
    if w > 0 && total `mod` w == 0
        then Just (total `div` w)
        else Nothing

calculateBuildingMatrixVec2 :: BuildingMatrix -> Maybe Vec2
calculateBuildingMatrixVec2 a = case (getBuildingMatrixX a, calculateBuildingMatrixY a) of
    (Just x, Just y) -> Just (x, y)
    _ -> Nothing

type Matrix = (Array Vec2 Value, Vec2)

buildMatrix :: BuildingMatrix -> Maybe Matrix
buildMatrix a = do
  (w, h) <- calculateBuildingMatrixVec2 a
  let grid = listArray ((0, 0), (h - 1, w - 1)) (getBuildingMatrixValue a)
  pure (grid, (w, h))

parseMatrixLoop :: BuildingMatrix -> String -> Maybe Matrix
parseMatrixLoop bm "" = buildMatrix bm
parseMatrixLoop bm (x:xs) = case x of
    '.' -> parseMatrixLoop (appendBuildingMatrixX bm Dot) xs
    '#' -> parseMatrixLoop (appendBuildingMatrixX bm Hashtag) xs
    ' ' -> parseMatrixLoop bm xs
    '\r' -> parseMatrixLoop bm xs
    '\n' -> parseMatrixLoop (completeBuildingMatrixX bm) xs
    _ -> Nothing

parseMatrix :: String -> Maybe Matrix
parseMatrix = parseMatrixLoop newBuildingMatrix

matrixSize :: Matrix -> Vec2
matrixSize = snd

matrixSizeX :: Matrix -> Int
matrixSizeX = vec2X . matrixSize

matrixSizeY :: Matrix -> Int
matrixSizeY = vec2Y . matrixSize

matrixVec2 :: Matrix -> Int -> Vec2
matrixVec2 m i = do
    let y = floor ((int2Double i) / (int2Double $ matrixSizeX m))
    (i - (y * matrixSizeX m), y)

matrixIsBounds :: Matrix -> Vec2 -> Bool
matrixIsBounds m (x, y) =
    x >= 0 && y >= 0 && x < matrixSizeX m && y < matrixSizeY m

matrixDataIn :: Matrix -> Vec2 -> Maybe Value
matrixDataIn m (x, y)
    | matrixIsBounds m (x, y) = Just (fst m ! (y, x))
    | otherwise               = Nothing

innerAllHashtags :: Int -> [Int] -> [Value] -> [Int]
innerAllHashtags _ acc [] = acc
innerAllHashtags i acc (x:xs) =
    if x == Hashtag
    then innerAllHashtags (i + 1) (acc ++ [i]) xs
    else innerAllHashtags (i + 1) acc xs

allHashtags :: Matrix -> [Int]
allHashtags = innerAllHashtags 0 [] . elems . fst

allHashtagsVec2 :: Matrix -> [Vec2]
allHashtagsVec2 m = Prelude.map (matrixVec2 m) . allHashtags $ m

isSquare :: Matrix -> Vec2 -> Int -> Maybe Bool
isSquare m (x, y) s = do
    lt <- matrixDataIn m $ (x, y)
    rt <- matrixDataIn m $ (x + s, y)
    lb <- matrixDataIn m $ (x, y + s)
    rb <- matrixDataIn m $ (x + s, y + s)
    let t = (lt == Hashtag) && (rt == Hashtag)
    let b = (lb == Hashtag) && (rb == Hashtag)
    Just (t && b)

innerCountPossibleSquares :: Int -> Int -> Matrix -> Vec2 -> Int
innerCountPossibleSquares s c m v = case isSquare m v s of
    Nothing -> c
    Just is -> innerCountPossibleSquares (s + 1) (if is then (c + 1) else c) m v

countPossibleSquares :: Matrix -> Vec2 -> Int
countPossibleSquares = innerCountPossibleSquares 1 0

innerCountSquares :: Int -> Matrix -> [Vec2] -> Int
innerCountSquares c _ [] = c
innerCountSquares c m (x:xs) = innerCountSquares (c + countPossibleSquares m x) m xs

countSquares :: Matrix -> [Vec2] -> Int
countSquares = innerCountSquares 0

isSquareRotated :: Matrix -> Vec2 -> Int -> Int -> Maybe Bool
isSquareRotated m (x, y) s r
  | r < s = do
      lt <- matrixDataIn m (x, y)
      rt <- matrixDataIn m (x + s - r, y + r)
      lb <- matrixDataIn m (x + s - 2 * r, y + s)
      rb <- matrixDataIn m (x - r, y + s - r)
      Just (lt == Hashtag && rt == Hashtag && lb == Hashtag && rb == Hashtag)
  | otherwise = Nothing

innerCountPossibleSquareRotations :: Int -> Int -> Int -> Matrix -> Vec2 -> Int
innerCountPossibleSquareRotations r c s m v
    | r >= s = c
    | otherwise =
        let n = case isSquareRotated m v s r of
                Just True -> c + 1
                _         -> c
            in innerCountPossibleSquareRotations (r + 1) n s m v

countPossibleSquareRotations :: Int -> Matrix -> Vec2 -> Int
countPossibleSquareRotations = innerCountPossibleSquareRotations 0 0

innerCountPossibleSquaresRotated :: Int -> Int -> Matrix -> Vec2 -> Int
innerCountPossibleSquaresRotated s c m v
    | s >= max (matrixSizeX m) (matrixSizeY m) = c
    | otherwise = innerCountPossibleSquaresRotated (s + 1) (c + (countPossibleSquareRotations s m v)) m v

countPossibleSquaresRotated :: Matrix -> Vec2 -> Int
countPossibleSquaresRotated = innerCountPossibleSquaresRotated 1 0

innerCountSquaresRotated :: Int -> Matrix -> [Vec2] -> Int
innerCountSquaresRotated c m xs =
  c + sum (parMap rdeepseq (countPossibleSquaresRotated m) xs)

countSquaresRotated :: Matrix -> [Vec2] -> Int
countSquaresRotated = innerCountSquaresRotated 0

main :: IO ()
main = do
    putStrLn "----------------- Day 3 -----------------"
    m <- fromMaybe (error "Invalid matrix data") . parseMatrix <$> readFile "./data/day3-puzzle1.txt"
    putStr "Puzzle 1: "
    print $ countSquares m . allHashtagsVec2 $ m
    putStr "Puzzle 2: "
    print $ countSquaresRotated m . allHashtagsVec2 $ m
