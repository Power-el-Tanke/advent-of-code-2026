import qualified Data.Map as M
import Data.Ord
import Data.Foldable
import Data.Function

mapColor :: Char -> Int
mapColor 'r' = 0
mapColor 'o' = 1
mapColor 'y' = 2
mapColor 'g' = 3
mapColor 'b' = 4
mapColor 'v' = 5


calcDiff :: Int -> Int -> Int
calcDiff goal point = let diff = goal - point in if diff > 0 then diff else 6 + diff

solution1:: String -> Int 
solution1 program = let compiled = map mapColor program
                    in solution' compiled 0 0
  where
    solution' [] point total = total
    solution' (c:cs) point total = solution' cs c total + calcDiff c point

solution2:: String -> Int
solution2 program = let parsed = map mapColor program 
                        counts = foldl (\acc x -> M.insertWith (+) x 1 acc) M.empty parsed
                        entryPoint = fst $ M.findMin counts
                      in solution2' entryPoint (6 * counts M.! entryPoint) (M.delete entryPoint counts)
  where
    solution2' :: Int -> Int -> M.Map Int Int -> Int
    solution2' e total counts
      | M.null counts = total
      | otherwise = let better = maximumBy (compare `on` (\x -> calcDiff x e)) $ M.keys counts
                      in solution2' better ((calcDiff better e) + total + 6 * ((counts M.! better) - 1)) $ M.delete better counts

main :: IO ()
main = do 
  input <- init <$> readFile "data.txt" 
  print $ solution1 input
  print $ solution2 input
