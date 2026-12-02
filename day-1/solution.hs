import qualified Data.Map as M
import Data.List (sortBy)
import Data.Ord

solve :: (Int -> Int -> Ordering) -> [Int] -> Int
solve op ids = product $ map fst $ take 3 $ sortBy (comparing snd) $ M.toList $ foldl (\acc x -> M.insertWith (+) x 1 acc) M.empty ids

main :: IO ()
main = do
  ids <- readFile "data.txt"
  let part1 = solve (\a b -> compare (Down a) (Down b)) $ map read $ lines ids
  let part2 = solve compare $ map read $ lines ids
  putStrLn $ "Part 1: " ++ show part1
  putStrLn $ "Part 2: " ++ show part2
