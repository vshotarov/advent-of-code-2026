module Main where

import qualified Common as AOC
import qualified Data.Set as S
import Data.Maybe (catMaybes)
import Data.List (sort)

main :: IO ()
main = do
    putStrLn "-- Solving day11 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let answer1 = foldl eval 2026 parsedInput
    let answer2 = sum . map (\(x,y) -> y-x+1) . S.toList
                . foldl back (S.singleton (2026,2026))
                $ reverse parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

type Condition = (Char,Integer)
data Op = Add Integer
        | Sub Integer
         deriving (Show, Eq)
type Instruction = (Op, Maybe Condition)

parse :: String -> [Instruction]
parse = map (f . drop 2 . words) . lines
  where f ["acc","+",x] = (Add (read x),Nothing)
        f [x,"-","acc"] = (Sub (read x),Nothing)
        f ["acc","+",x,"if","acc","<",y] = (Add (read x),Just ('<',read y))
        f ["acc","+",x,"if","acc",">",y] = (Add (read x),Just ('>',read y))
        f [x,"-","acc","if","acc","<",y] = (Sub (read x),Just ('<',read y))
        f [x,"-","acc","if","acc",">",y] = (Sub (read x),Just ('>',read y))
        f l = error $ "bad line: " ++ show l

evalCondition :: Condition -> Integer -> Bool
evalCondition ('<',y) x = x < y
evalCondition ('>',y) x = x > y
evalCondition _ _ = error "bad condition"

eval :: Integer -> Instruction -> Integer
eval acc (Add x,Nothing)                      = acc + x
eval acc (Sub x,Nothing)                      = x - acc
eval acc (Add x,Just c) | evalCondition c acc = acc + x
eval acc (Sub x,Just c) | evalCondition c acc = x - acc
eval acc _ = acc

type Range = (Integer,Integer)

clip :: Range -> Condition -> Maybe Range
clip (a,b) c@(o,y)
  | not (evalCondition c a) && not (evalCondition c b) = Nothing
  | otherwise = Just (if evalCondition c a then a else e,
                      if evalCondition c b then b else e)
  where e = if o == '<' then y-1 else y+1

back :: S.Set Range -> Instruction -> S.Set Range
back rs (Add x,Nothing) = S.map (\(a,b) -> (a-x,b-x)) rs
back rs (Sub x,Nothing) = S.map (\(a,b) -> (x-b,x-a)) rs
back rs (op,Just c@(o,y)) =
  simplify . S.fromList . concatMap f $ S.toList rs
  where
    f r = catMaybes [clip r c', clip (unapply op r) c]
    c' = if o == '<' then ('>',y-1) else ('<',y+1)
    unapply (Add x) (a,b) = (a-x,b-x)
    unapply (Sub x) (a,b) = (x-b,x-a)

simplify :: S.Set Range -> S.Set Range
simplify ranges = S.fromList . go $ sort $ S.toList ranges
  where go [] = []
        go [x] = [x]
        go ((a,b):(c,d):rs)
          | b >= (c-1) = go ((a, max b d):rs)
          | otherwise = (a,b):go ((c,d):rs)
