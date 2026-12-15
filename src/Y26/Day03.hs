module Y26.Day03 where

import Data.Array.Unboxed qualified as AU
import Data.List as L
import Data.Ratio as R

type Coord = (Int, Int)

type Grid = AU.UArray Coord Char

inBounds :: Grid -> Coord -> Bool
inBounds grid coord =
  AU.inRange (AU.bounds grid) coord

toCoord :: (R.Ratio Int, R.Ratio Int) -> Maybe Coord
toCoord (x, y)
  | R.denominator x == 1 && R.denominator y == 1 = Just (R.numerator x, R.numerator y)
  | otherwise = Nothing

isValidCorner :: Grid -> (R.Ratio Int, R.Ratio Int) -> Bool
isValidCorner grid point =
  case toCoord point of
    Just coord -> inBounds grid coord && grid AU.! coord == '#'
    Nothing -> False

parseInput :: String -> Grid
parseInput content =
  let lns = lines content
      h = length lns
      w = case lns of
        [] -> 0
        (x : _) -> length x
   in AU.listArray ((0, 0), (h - 1, w - 1)) (concat lns)

checkSquare :: Grid -> Coord -> Int -> Bool
checkSquare grid (x, y) len =
  all (== '#') corners
  where
    (x', y') = (x + len - 1, y + len - 1)
    corners = [grid AU.! c | c <- [(x', y), (x, y'), (x', y')]]

squareCount :: Grid -> Coord -> Int
squareCount grid coord@(x, y) =
  length $ filter (checkSquare grid coord) [2..ds]
  where (_, (len, _)) = AU.bounds grid
        ds = len - (max x y) + 1

diagonals :: Grid -> [(Coord, Coord)]
diagonals grid =
  let corners = [coord | (coord, '#') <- AU.assocs grid]
  in [(a, d) | (a:rest) <- tails corners, d <- rest]

checkRotatedSquare :: Grid -> (Coord, Coord) -> Bool
checkRotatedSquare grid ((x1, y1), (x2, y2)) =
  all (isValidCorner grid) [b, c]
  where (mx, my) = ((x1 + x2) R.% 2, (y1 + y2) R.% 2)
        (dx, dy) = (((x2 R.% 1) - mx), ((y2 R.% 1) - my))
        b = (mx - dy, my + dx)
        c = (mx + dy, my - dx)
  
solutionOne :: IO ()
solutionOne = do
  content <- readFile "src/Y26/inputs/Day03.txt"
  let grid = parseInput content
  print $ sum [squareCount grid coord | (coord, '#') <- AU.assocs grid]

solutionTwo :: IO ()
solutionTwo = do
  content <- readFile "src/Y26/inputs/Day03.txt"
  let grid = parseInput content
  print $ length (filter (checkRotatedSquare grid) (diagonals grid)) `div` 2
