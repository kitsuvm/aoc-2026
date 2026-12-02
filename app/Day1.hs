module Day1(main) where
import Data.List.NonEmpty (sort, NonEmpty((:|)), group1, reverse, sortBy, fromList)

countElems :: (Ord a) => NonEmpty a -> NonEmpty (a, Int)
countElems = fmap (\(x :| xs) -> (x, 1 + length xs)) . group1 . sort

take3Elems :: NonEmpty a -> NonEmpty a
take3Elems (x :| xs) = x :| take 2 xs

max3CountedElems :: NonEmpty (a, Int) -> NonEmpty a
max3CountedElems = fmap fst . take3Elems . Data.List.NonEmpty.reverse . sortBy (\(_, x) (_, y) -> compare x y)

min3CountedElems :: NonEmpty (a, Int) -> NonEmpty a
min3CountedElems = fmap fst . take3Elems . sortBy (\(_, x) (_, y) -> compare x y)

puzzle1 :: NonEmpty Int -> Int
puzzle1 = product . max3CountedElems . countElems

puzzle2 :: NonEmpty Int -> Int
puzzle2 = product . min3CountedElems . countElems

main :: IO ()
main = do
    putStrLn "----------------- Day 1 -----------------"
    putStr "Puzzle 1: "
    readFile "./data/day1-puzzle1.txt" >>= print . puzzle1 . fromList . map read . lines
    putStr "Puzzle 2: "
    readFile "./data/day1-puzzle1.txt" >>= print . puzzle2 . fromList . map read . lines
