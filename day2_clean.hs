import Data.List (elemIndex, sortOn)
import Data.Maybe (mapMaybe)


colours :: String
colours = "roygbv"
visitOrder :: String
visitOrder = "rvbgyo"

parse :: String -> [Int]
parse = mapMaybe (`elemIndex` colours)

-- Steps from one colour to the next waypoint of another, same colour is a full lap
distance :: Int -> Int -> Int
distance from to
  | d == 0    = 6
  | otherwise = d
  where
    d = (to - from) `mod` 6

-- Total distance of a program, starting on red (0)
travel :: [Int] -> Int
travel xs = sum (zipWith distance (0 : xs) xs)

part1 :: String -> Int
part1 = travel . parse

part2 :: String -> Int
part2 = travel . parse . sortOn (`elemIndex` visitOrder)

main :: IO ()
main = do
  input <- readFile "day2.in"
  putStrLn ("Part 1: " ++ show (part1 input))
  putStrLn ("Part 2: " ++ show (part2 input))