module Day2(main) where
import Control.Monad ((<=<))
import Data.List (sortBy, delete)
import Data.List.NonEmpty (NonEmpty((:|)), nonEmpty, toList, filter)
import Data.Char (isSpace)
import Data.Maybe (listToMaybe)

data Color = R | O | Y | G | B | V
    deriving (Eq, Show)

parseColorChar :: Char -> Maybe Color
parseColorChar 'r' = Just R
parseColorChar 'o' = Just O
parseColorChar 'y' = Just Y
parseColorChar 'g' = Just G
parseColorChar 'b' = Just B
parseColorChar 'v' = Just V
parseColorChar _ = Nothing

parseColors :: String -> Maybe (NonEmpty Color)
parseColors = nonEmpty <=< traverse parseColorChar

generatePattern :: Color -> Color
generatePattern R = O
generatePattern O = Y
generatePattern Y = G
generatePattern G = B
generatePattern B = V
generatePattern V = R

stepsUntil :: Color -> Color -> Int -> (Color, Int)
stepsUntil v c s =
    let n = generatePattern c
        s' = s + 1
    in if v == n
        then (n, s')
        else stepsUntil v n s'

runProgram :: (Color, Int) -> [Color] -> Int
runProgram (_, t) [] = t
runProgram (c, t) (v:vr) = runProgram (stepsUntil v c t) vr

puzzle1 :: [Color] -> Int
puzzle1 = runProgram (R, 0)


fullPattern :: NonEmpty Color
fullPattern = R :| [O, Y, G, B, V]

distancesWithin :: Color ->  [Color] -> [(Color, Int)]
distancesWithin c f = map (\v -> stepsUntil v c 0) . Data.List.NonEmpty.filter (\v -> v `elem` f) $ fullPattern

maxDistanceWithin :: Color -> [Color] -> Maybe Color
maxDistanceWithin c f = listToMaybe . fmap fst . take 1 . reverse . sortBy (\(_, v1) (_, v2) -> compare v1 v2) $ distancesWithin c f

rearrangeMaxDistance :: Color -> [Color] -> [Color] -> [Color]
rearrangeMaxDistance _ r [] = r
rearrangeMaxDistance v r x = case maxDistanceWithin v x of
    Nothing -> r ++ x
    Just c -> rearrangeMaxDistance c (r ++ [c]) (delete c x)

puzzle2 :: [Color] -> Int
puzzle2 a = runProgram (R, 0) $ rearrangeMaxDistance R [] a

runPuzzles :: NonEmpty Color -> IO ()
runPuzzles a = do
    let a' = toList a
    putStr "Puzzle 1: "
    print $ puzzle1 a'
    putStr "Puzzle 2: "
    print $ puzzle2 a'

main :: IO ()
main = do
    putStrLn "----------------- Day 2 -----------------"
    maybe (error "Invalid color sequence") runPuzzles
     . parseColors
     . Prelude.filter (not . isSpace)
     =<< readFile "./data/day2-puzzle1.txt"
