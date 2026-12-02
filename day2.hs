import Data.List (elemIndex)
import Data.Maybe (mapMaybe)
import Data.List (sort, group, sortOn)

colours :: String
colours = "roygbv"

ordercolours :: String
ordercolours = "rvbgyo"

parse :: [Char] -> [Int]
parse = mapMaybe(\x -> elemIndex x colours )

modcheck :: Int -> Int -> Int
modcheck a b = if mod (b - a) 6 == 0 then 6
    else mod (b - a) 6

solve1 :: [Int] -> Int
solve1 xs = sum $ zipWith modcheck (0:xs) xs

rearrange :: String -> String
rearrange = sortOn (\c -> elemIndex c ordercolours)

solve2 :: String -> Int
solve2 = solve1 . parse . rearrange


main :: IO ()
main = do
  input <- readFile "day2.in"
  print ( solve1 $ parse (input))
  print ( solve2 (input))