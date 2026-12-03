module Main where

import qualified Common as AOC
import qualified Data.Set as S

main :: IO ()
main = do
    putStrLn $ "-- Solving day03 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ (AOC.truncateString $ show parsedInput)

    -- Solve
    let numSquares predicate (x,y) =
          length . filter (all (`S.member` treesSet)) . map toSquare
          $ filter (predicate (x,y)) parsedInput
          where treesSet = S.fromList parsedInput
                toSquare (x',y') = [(x,y),(x+dx,y+dy),(x+dx-dy,y+dx+dy),(x-dy,y+dx)]
                                   where (dx,dy) = (x'-x,y'-y)
        sumNumSquares predicate = foldl (\acc p -> acc + numSquares predicate p) 0 parsedInput
    let answer1 = sumNumSquares (\(x,y) (x',y') -> x'>x && y'==y)
    let answer2 = sumNumSquares (\(x,y) (x',y') -> x'>x && y'>=y)

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

parse :: String -> [(Int,Int)]
parse input = concat $ [[(x,y) | (c,x) <- zip line [0..], c == '#']
                       | (line, y) <- zip (lines input) [0..]]
