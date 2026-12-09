module Main where

import qualified Common as AOC
import qualified Data.Map as M

main :: IO ()
main = do
    putStrLn "-- Solving day07 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let answer1 = solvePart "SHOVEL" parsedInput
    let answer2 = solvePart "X" parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

solvePart :: String -> [Equation] -> (Integer, Integer)
solvePart target equations = (get (target++"_x"), get (target++"_y"))
  where solved = gaussian equations
        getEq k = case filter ((k `M.member`) . coefficients) solved of
          [] -> error $ "could not find equation that has coeff " ++ k
          (eq:_) -> eq
        get k = let (Equation coeffs konst) = getEq k
                 in negate $ konst `div` (coeffs M.! k)

type Point = (Integer,Integer)
data Ins = Concrete (Integer,Integer)
         | Delta String (Integer,Integer)
         | Between String String
         deriving (Show, Eq)

parse :: String -> [Equation]
parse = concatMap (uncurry toEq . parseOne . words) . lines
  where toCoords = AOC.mapTuple read . AOC.splitOnceOn "," . filter (/='+')
        parseOne [a,"is","at",xy] = (a, Concrete $ toCoords xy)
        parseOne [a,"is",xy,"from",b] = (a, Delta b $ toCoords xy)
        parseOne [a,"is","between",b,"and",c] = (a, Between b c)
        parseOne x = error $ "unrecognised input" ++ concat x

data Equation =
  Equation { coefficients :: M.Map String Integer, const :: Integer }
  deriving (Show)

toEq :: String -> Ins -> [Equation]
toEq k (Concrete (x,y)) = [
  Equation (M.singleton (k++"_x") (-1)) x,
  Equation (M.singleton (k++"_y") (-1)) y]
toEq k (Delta a (x,y)) = [
  Equation (M.fromList [(k++"_x",-1),(a++"_x",1)]) x,
  Equation (M.fromList [(k++"_y",-1),(a++"_y",1)]) y]
toEq k (Between a b) = [
  Equation (M.fromList [(k++"_x",-2),(a++"_x",1),(b++"_x",1)]) 0,
  Equation (M.fromList [(k++"_y",-2),(a++"_y",1),(b++"_y",1)]) 0]

eliminate :: String -> Equation -> Equation -> Equation
eliminate x (Equation cFrom _) _ | not $ x `M.member` cFrom =
  error "var to eliminate not in from"
eliminate x (Equation cFrom kFrom) to@(Equation cTo kTo)
  | not $ x `M.member` cTo = to
  | otherwise = let vTo = cTo M.! x
                    vFrom = (cFrom M.! x) 
                    cs' = M.filter (/=0)
                        $ M.unionWith (+) (M.map (*vFrom) cTo)
                                          (M.map (* negate vTo) cFrom)
                 in Equation cs' (vFrom * kTo - vTo * kFrom)

gaussian :: [Equation] -> [Equation]
gaussian = go []
  where go done [] = done
        go done (eq:eqs) =
          case M.keys $ coefficients eq of
            [] -> go done eqs
            (x:_) -> go (eq : map (eliminate x eq) done)
                        (map (eliminate x eq) eqs)
