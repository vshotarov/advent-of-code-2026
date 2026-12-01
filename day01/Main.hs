module Main where

import qualified Common as AOC
import qualified Data.Map as M

main :: IO ()
main = do
    putStrLn $ "-- Solving day01 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ (AOC.truncateString $ show parsedInput)

    -- Solve
    let takeEnd n xs = drop (length xs - n) xs
    let answer1 = product . map fst $ takeEnd 3 parsedInput
    let answer2 = product . map fst $ take 3 parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

parse :: String -> [(Int,Int)]
parse = AOC.sortBySnd . M.toList . AOC.counts . map read . lines
