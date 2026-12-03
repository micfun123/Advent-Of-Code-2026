import Data.Set (Set)
import qualified Data.Set as Set

type Pos = (Int, Int)
rowTrees :: Int -> String -> [Pos]
rowTrees r row = map (\(c, _) -> (r, c)) (filter (\(_, ch) -> ch == '#') (zip [0..] row))



parse :: String -> Set.Set Pos
parse input = Set.fromList (concat (zipWith rowTrees [0..] (lines input)))

isSquare :: Set.Set Pos -> Pos -> Int -> Bool
isSquare trees (r, c) k =
  Set.member (r, c + k) trees
    && Set.member (r + k, c) trees
    && Set.member (r + k, c + k) trees


solve1 :: Set Pos -> Int
solve1 trees =
  length [ () | (r, c) <- Set.toList trees
              , k <- [1 .. maxC - c]
              , isSquare trees (r, c) k ]
  where maxC = maximum (map snd (Set.toList trees))
  
main :: IO ()
main = do
  input <- readFile "day3.in"
  print (solve1 (parse (input)))
