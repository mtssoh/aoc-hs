module Y26.Day02 where

import Data.Char qualified as Char
import Data.Map qualified as Map
-- import Data.List qualified as List
-- import Data.Ord qualified as Ord

data Solution = I | II deriving (Eq)
data Color = R | O | Y | G | B | V deriving (Show, Eq, Enum, Read, Ord)

stepsColor :: Color -> Color -> Int
stepsColor currColor nextColor =
  case compare currColor nextColor of
    EQ -> 6
    LT -> fromEnum nextColor - fromEnum currColor
    GT -> 6 - fromEnum currColor + fromEnum nextColor

-- rearrangeColors :: [Color] -> [Color]
-- rearrangeColors colors =
--   List.unfoldr nextBest (R, colors)
--   where nextBest (_, []) = Nothing
--         nextBest (color, colorsTrack) = 
--           let best = List.maximumBy (Ord.comparing $ stepsColor color) colorsTrack
--           in Just (best, (best, List.delete best colorsTrack))

betterRearrangeColors :: [Color] -> [Color]
betterRearrangeColors colors = 
  let colorsMap = foldr (\k v -> Map.insertWith (+) k 1 v) Map.empty colors
      order = [R, V, B, G, Y, O]
  in concatMap (\c -> replicate (Map.findWithDefault 0 c colorsMap) c) order
  
solution :: ([Color] -> [Color]) -> IO ()
solution fn = do
  content <- readFile "src/Y26/inputs/Day02.txt"
  let mappedContent = init $ map (\c -> read [Char.toUpper c]) content
  print $ foldl' stepsColor' 0 (fn mappedContent)
  where stepsColor' idx nextColor =
          idx + stepsColor (toEnum $ idx `mod` 6) nextColor

solutionOne :: IO ()
solutionOne = solution id

solutionTwo :: IO ()
solutionTwo = solution betterRearrangeColors
  

