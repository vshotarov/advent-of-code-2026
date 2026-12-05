module Main where

import qualified Common as AOC
import qualified Data.Set as S

main :: IO ()
main = do
    putStrLn "-- Solving day05 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let answer1 = sum . S.fromList . map (play 0) $ cartesian 3 parsedInput
    let answer2 = sum $ reachable parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

parse :: String -> [Op]
parse = map (parseOp . init . drop 1) . words

data Op = Append Int
        | Mult Int
        | Div Int
        | Oct
        | Bksp
        | Remap Char Char
        deriving (Show, Eq)

parseOp :: String -> Op
parseOp ('*':n)       = Mult $ read n
parseOp ('/':n)       = Div $ read n
parseOp "oct"         = Oct
parseOp "bksp"        = Bksp
parseOp [a,'-','>',b] = Remap a b
parseOp n             = Append $ read n

play :: Int -> [Op] -> Int
play = foldl apply

apply :: Int -> Op -> Int
apply s (Append n)  = s*10+n
apply s (Mult n)    = s*n
apply s (Div n)     = s `div` n
apply s Oct         = decToList $ decToOct s
apply s Bksp        = s `div` 10
apply s (Remap a b) = s'
  where s' = read $ map (\i -> if i == a then b else i) $ show s

cartesian :: Int -> [a] -> [[a]]
cartesian 0 _ = [[]]
cartesian n bag = [x:xs | x <- bag, xs <- cartesian (n-1) bag]

decToOct :: Int -> [Int]
decToOct = reverse . go
  where go dec
          | dec < 8 = [dec]
          | otherwise = (dec `mod` 8):go (dec `div` 8)

octToDec :: [Int] -> Int
octToDec oct = sum $ zipWith (*) (iterate (*8) 1) $ reverse oct

decToList :: [Int] -> Int
decToList oct = sum $ zipWith (*) (iterate (*10) 1) $ reverse oct

reachable :: [Op] -> [Int]
reachable ops = go S.empty [0]
  where go seen [] = S.toList seen
        go seen (x:xs)
          | x `S.member` seen = go seen xs
          | x > 9999 = go seen xs
          | otherwise = go (S.insert x seen)
                           (map (play x . (:[])) ops ++ xs)
