import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))

parse :: String -> [Int]
parse = map read . lines

solve :: [Int] -> Int
solve = product . map (\(x:_) -> x) . take 3 . sortOn (Down . length) . group . sort 

solve2:: [Int] -> Int
solve2 = product . map (\(x:_) -> x) . take 3 . sortOn length . group . sort

main :: IO ()
main = do
  input <- readFile "day1.in"
  print "Part 1"
  print (solve (parse input))

  print "Part 2"
  print (solve2 (parse input))
