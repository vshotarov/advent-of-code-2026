module Main where

import qualified Common as AOC
import qualified Data.Map.Strict as M
import Data.List (sortOn)

main :: IO ()
main = do
    putStrLn $ "-- Solving day02 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = toInts input
    putStrLn $ "Parsed input: " ++ (AOC.truncateString $ show parsedInput)

    -- Solve
    let answer1 = distanceTravelled parsedInput
    let answer2 = distanceTravelled
                $ sortOn (longestStepOrder M.!) parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

waypoints :: M.Map Char Int
waypoints = M.fromList $ zip "roygbv" [0..]

longestStepOrder :: M.Map Int Int
longestStepOrder = M.fromList $ zip (toInts "rvbgyo") [0..]

toInts :: String -> [Int]
toInts = map (waypoints M.!)

distanceTravelled :: [Int] -> Int
distanceTravelled xs = sum $ zipWith step (0:xs) xs
  where n = M.size waypoints
        step c x = (x-c-1) `mod` n + 1
