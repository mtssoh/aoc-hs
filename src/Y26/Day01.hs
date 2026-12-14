module Y26.Day01 where

import Data.List qualified as List
import Data.Map qualified as Map
import Data.Ord qualified as Ord

parseInput :: String -> Map.Map Int Int
parseInput =
    foldr (\k m -> Map.insertWith (+) k 1 m) Map.empty . map read . lines

sortMapByVal :: (Ord b) => (Int -> b) -> Map.Map Int Int -> [(Int, Int)]
sortMapByVal order =
    List.sortOn (order . snd) . Map.toList

solution :: (Ord a) => (Int -> a) -> IO ()
solution order = do
    content <- readFile "src/Y26/inputs/Day01.txt"
    print $ (product . map fst . take 3 . (sortMapByVal order) . parseInput) content

solutionOne :: IO ()
solutionOne = solution Ord.Down

solutionTwo :: IO ()
solutionTwo = solution id
