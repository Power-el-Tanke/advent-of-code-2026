{-# LANGUAGE LambdaCase #-}

import Data.Array as A
import Data.Array.IArray as IA
import Data.Function (on)
import Data.List
import Data.Ord (compare)
import qualified Data.Set as S

parseForest :: String -> A.Array (Int, Int) Bool
parseForest input =
  let indices = elemIndices '\n' input
      len = indices !! 0 - 1
      hei = length indices - 1
   in IA.listArray ((0, 0), (hei, len)) $ map (\case '.' -> False; '#' -> True) $ filter (`elem` ['.', '#']) input

solution1 :: A.Array (Int, Int) Bool -> Int
solution1 forest =
  let trees = groupBy ((==) `on` (fst . fst)) $ filter snd $ A.assocs forest
      verticalBound = fst $ snd $ A.bounds forest
   in sum $ map (countSquares verticalBound 0) trees
 where
  countSquares vb t [] = t
  countSquares vb t [_] = t
  countSquares vb t (x : xs) =
    let xSquares = length $ filter (isSquare vb x) xs
     in countSquares vb (t + xSquares) xs
  isSquare vb ((i1, j1), _) ((i2, j2), _) =
    let bottom = i1 + (j2 - j1)
     in if bottom <= vb
          then forest A.! (bottom, j1) && forest A.! (bottom, j2)
          else False

solution2 :: String -> Int
solution2 input =
  let trees = treeList 0 0 input
      treeSet = S.fromList trees
   in countSquares 0 trees treeSet
 where
  treeList i j [] = []
  treeList i j ('#' : xs) = (i, j) : treeList i (j + 1) xs
  treeList i j ('.' : xs) = treeList i (j + 1) xs
  treeList i j (_ : xs) = treeList (i + 1) 0 xs
  countSquares t [] ts = t
  countSquares t [_] ts = t
  countSquares t (x : xs) ts = countSquares ((+ t) $ length $ filter (makesSquare ts x) xs) xs ts
  makesSquare ts (i1, j1) (i2, j2) =
    let hDistance = j2 - j1
        vDistance = i2 - i1
     in hDistance > 0 && vDistance >= 0 && S.member (i1 + hDistance, j1 - vDistance) ts && S.member (i2 + hDistance, j2 - vDistance) ts

main = do
  input <- readFile "data.txt"
  putStrLn $ "Solution 1: " ++ (show $ solution1 $ parseForest input)
  putStrLn $ "Solution 2: " ++ (show $ solution2 input)
