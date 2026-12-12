module Main where

import qualified Common as AOC
import Data.List.Split (splitOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Maybe (fromJust)

main :: IO ()
main = do
    putStrLn "-- Solving day10 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let flooded = map (M.unionsWith min . flood) parsedInput
    let robots = map (M.keys . M.filter (==Robot)) parsedInput
    let answer1 = product $ zipWith (\f rs -> sum $ map (f M.!) rs) flooded robots
    let answer2 = product $ zipWith (\f g -> fromJust $ dfs f g) flooded parsedInput

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

type Point = (Int,Int)
data Cell = Robot | Crystal | Shelter | Path
          deriving (Show, Eq, Ord)
type Grid = M.Map Point Cell

parse :: String -> [Grid]
parse = map (f . lines) . splitOn "\n\n"
  where toCell = (M.fromList [('.',Path),('#',Crystal),('@',Robot),('S',Shelter)] M.!)
        f ls = M.fromList $ concat [[((x,y), toCell c) | (x,c) <- zip [0..] l] | (y,l) <- zip [0..] ls]

draw :: Grid -> String
draw g = concat [[toChar (g M.! (x,y)) | x <- [0..maxX]] ++ "\n"| y <- [0..maxY]]
  where charMap = [('.',Path),('#',Crystal),('@',Robot),('S',Shelter)]
        toChar = (M.fromList (map (\(v,k) -> (k,v)) charMap) M.!)
        (xs,ys) = unzip $ M.keys g
        (maxX,maxY) = (maximum xs, maximum ys)

flood :: Grid -> [M.Map Point Int]
flood grid = map f $ M.keys $ M.filter (==Shelter) grid
  where f start = go M.empty [(0,start)]
          where go seen [] = seen
                go seen ((i,p):ps)
                  | p `M.member` seen = go seen ps
                  | otherwise = go (M.insert p i seen) (ps ++ ns i p)
                ns i (x,y) = map (\n -> (i+1,n)) $ filter ((/=Crystal)
                           . (grid M.!)) [(x-1,y),(x,y-1),(x+1,y),(x,y+1)]

dfs :: M.Map Point Int -> Grid -> Maybe Int
dfs flooded grid' = go S.empty $ S.fromList [(score (0,start),(0,start))]
  where robots = M.keys . M.filter (==Robot)
        start = S.fromList $ robots grid'

        grid = M.map (\c -> if c == Robot then Path else c) grid'
        goal = S.fromList . M.keys $ M.filter (==Shelter) grid'

        next (l,rs) = map (\d -> (l+1,S.map (step d) rs)) ds
          where ds = [(-1,0),(0,-1),(1,0),(0,1)]
                step (dx,dy) (x,y) = case grid M.! (x+dx,y+dy) of
                  Crystal -> (x,y)
                  _ -> (x+dx,y+dy)

        score (l,rs) = l + maximum (map nearestD $ S.toList rs)
          where nearestD p = M.findWithDefault 10000000000 p flooded

        push states queue = foldr (\s -> S.insert (score s, s)) queue states

        go seen queue = case S.minView queue of
          Just ((_,(_,rs)), queue') | rs `S.member` seen -> go seen queue'
          Just ((_,(l,rs)), _) | rs == goal -> Just l
          Just ((_,(l,rs)), queue') ->
            go (S.insert rs seen) (push (next (l,rs)) queue')
          Nothing -> Nothing
