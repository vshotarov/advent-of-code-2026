module Main where

import qualified Common as AOC
import Data.List (transpose)
import Data.List.Split (chunksOf)
import Data.Maybe (fromMaybe)

main :: IO ()
main = do
    putStrLn $ "-- Solving day04 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = lines input
    putStrLn $ "Parsed input: " ++ (AOC.truncateString $ show parsedInput)

    -- Solve
    let answer1 = sum $ map (length . decode) parsedInput
    let answer2 = length . decode $ concat parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

decode :: String -> String
decode code = go 1
  where go n = fromMaybe (go (n+1))
             $ traverse resolve . transpose $ chunksOf n code

resolve :: String -> Maybe Char
resolve col = case filter (/='?') col of
  []                     -> Just 'A'
  (c: cs) | all (==c) cs -> Just c
  _                      -> Nothing
