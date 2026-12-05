module Main (main) where

import qualified Data.HashMap.Strict as HashMap
import           Data.List           (elemIndex, group, maximumBy, sort, sortBy)
import           Data.Maybe          (fromMaybe)
import           Data.Ord            (comparing)
import           Debug.Trace         (traceShow)



-- Day 2 Part 1 Algo
-- we find the first instance of `currPos` (Char) to get `indexCurrPos` (Int), where the index based on `steps`. We then find the
-- first instance of the `targetPos` (Char) and get `indexTargetPos`. If it's behind `indexCurrPos`, just add 6
steps :: [Char]
steps = ['r', 'o', 'y', 'g', 'b', 'v']


getIndexDiff :: Char -> Char -> Int
getIndexDiff currPos targetPos =
  let
    indexCurrPos = fromMaybe 0 (elemIndex currPos steps)
    indexTargetPos = fromMaybe 0 (elemIndex targetPos steps)
  in
    (indexTargetPos - indexCurrPos) `mod` length steps

iterateProgram :: Char -> [Char] -> Int -> Int
iterateProgram _ [] runningTotal = runningTotal
iterateProgram currPos (targetPos:remainingSteps) runningTotal =
  let
    indexDiff' = getIndexDiff currPos targetPos
    matchHandled = if indexDiff' == 0 then 6 else indexDiff'
  -- in  traceShow (currPos, targetPos, indexDiff') $
  --       iterateProgram targetPos remainingSteps (runningTotal + indexDiff')
  in
    iterateProgram targetPos remainingSteps (runningTotal + matchHandled)


-- Day 2 Part 2 Algo
-- if the dictionary (HashMap) is non-empty
--     If the `currPos` is in the dictionary, multiply 6 by the number of keys
--     else, find the furthest from curr and add the index, which should put us back into the first case on the next recursion step
-- else
--     return the final runningTotal
greedilyIterateProgram :: Char -> HashMap.HashMap Char Int -> Int -> Int
greedilyIterateProgram currPos counts runningTotal
  | HashMap.null counts = runningTotal  -- check
  | otherwise = case HashMap.lookup currPos counts of
      Just n ->
        greedilyIterateProgram currPos (HashMap.delete currPos counts) (runningTotal + 6 * n)  -- just short-circuit
      Nothing ->
        let
          -- currPos has no more counts, so find the next position that represents the greatest diff
          targetPos = maximumBy (comparing (getIndexDiff currPos)) (HashMap.keys counts)
          decrement n = if n > 1 then Just (n - 1) else Nothing
        in
          greedilyIterateProgram targetPos (HashMap.update decrement targetPos counts)
            (runningTotal + getIndexDiff currPos targetPos)


main :: IO ()
main = do
  instructionSteps' <- readFile "data_inputs/02_1.txt"
  let instructionSteps = filter (`elem` steps) instructionSteps'

  let currPos = 'r'

  -- Get the counts first
  let counts = HashMap.fromListWith (+) [(x, 1) | x <- instructionSteps]


  -- -- Solve first problem
  -- print (length instructionSteps', length instructionSteps)
  -- print (map (\g -> (head g, length g)) . group . sort $ instructionSteps')
  -- let res = iterateProgram currPos instructionSteps 0
  -- putStrLn $ show res

  -- Solve the second problem
  print (greedilyIterateProgram currPos counts 0)


  pure () --"done"
