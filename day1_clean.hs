import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))

parse :: String -> [Int]
parse = map read . lines

ordFreq :: Ord k => ([Int] -> k) -> [Int] -> [[Int]]
ordFreq key = sortOn key . group . sort

solveBy :: Ord k => ([Int] -> k) -> [Int] -> Int
solveBy key = product . map (\(x:_) -> x) . take 3 . ordFreq key

main :: IO ()
main = do
  xs <- parse <$> readFile "day1.in"
  putStrLn "Part 1"
  print (solveBy (Down . length) xs)
  putStrLn "Part 2"
  print (solveBy length xs)