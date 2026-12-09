module Main where

import qualified Common as AOC

main :: IO ()
main = do
    putStrLn "-- Solving day08 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput@(seed,start,len) = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let str = seed ++ concatMap (\n -> reverse $ take n $ drop (n-1) str) [1..]
    let answer1 = take len $ drop (start-1) str
    let start2 = start+100000000000000
        (finalStep,finalLen) = (s-1,l)
            where (s,l) = AOC.firstWhere ((>=start2+len) . snd)
                        . zip [1..] $ scanl (+) (length seed) [1..]
        ee = start2 - (finalLen-finalStep)
    let answer2 = take len $ drop (ee-1) $ reverse $ take finalStep $ drop (finalStep-1) str

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

type Input = (String, Int, Int)

parse :: String -> Input
parse input = case map (extract . words) $ lines input of
    [seed,start,len] -> (seed, read start, read len)
    _ -> error "bad input"
  where extract ["Seed:", s] = s
        extract ["Password", "start:", s] = s
        extract ["Password", "length:", l] = l
        extract x = error $ "bad input" ++ show x
