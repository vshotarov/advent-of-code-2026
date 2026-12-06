module Main where

import qualified Common as AOC
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List.Split (splitOn)
import Data.List (sortOn, tails, zip3)

main :: IO ()
main = do
    putStrLn "-- Solving day06 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let grid = toGrid parsedInput
    let answer1 = part1 grid
    let answer2 = part2 grid

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

type Light = String
type Network = M.Map Light [Light]
type Point = (Int,Int)
type Grid = M.Map Light Point

parse :: String -> Network
parse = M.fromListWith (++) . concatMap f . lines
  where f ln = let (l,r) = AOC.mapTuple (splitOn ",") $ AOC.splitOnceOn "-" ln
                in (head l,r):map (\rr -> (rr,l)) r

toGrid :: Network -> Grid
toGrid network = M.fromList
               $ [(c,(x,y)) | (y,ca,cb) <- zip3 [0..] side other,
                              (x,c) <- zip [0..] $ path network ca cb]
  where corners = M.keys $ M.filter ((==2) . length) network
        (side:rest) = sortOn length [path network a b
                                    | a:bs <- tails corners, b <- bs]
        opposite = AOC.firstWhere
                   (S.disjoint (S.fromList side) . S.fromList) rest
        pa = path network (head side) (head opposite)
        other = if length pa /= length side then reverse opposite else opposite

part1 :: Grid -> Light
part1 grid = fst . AOC.firstWhere ((==c) . snd) $ M.toList grid
  where (xs,ys) = unzip $ M.elems grid
        (minX,maxX) = (minimum xs, maximum xs)
        (minY,maxY) = (minimum ys, maximum ys)
        c = ((minX+maxX)`div`2, (minY+maxY)`div`2)

rotate :: Grid -> Grid
rotate = M.map (\(x,y) -> (-y,x))

offset :: Point -> Grid -> Grid
offset (x,y) = M.map (\(x',y') -> (x+x',y+y'))

part2 :: Grid -> Point
part2 grid = grid' M.! "2026" -- "7"
  where goal = M.fromList [("1",(47,30)),("2",(29,59)),("3",(56,35))] :: Grid
        --goal = M.fromList [("1",(11,20)),("2",(10,22)),("3",(12,20))] :: Grid
        rotations = take 4 $ iterate rotate grid
        flipX = M.map (\(x,y) -> (-x,y))
        rotations' = rotations ++ map flipX rotations
        aligned = map (align goal) rotations'
        sub (x,y) (x',y') = (x-x',y-y')
        align a b = let d = sub (a M.! "1") (b M.! "1") in offset d b
        grid' = AOC.firstWhere (goal `M.isSubmapOf`) aligned

path :: Network -> Light -> Light -> [Light]
path network from to = go S.empty [(from, [])]
  where next l p = map (\n -> (n,l:p)) $ network M.! l
        go _ [] = error "no path"
        go seen ((l,p):queue)
          | l `S.member` seen = go seen queue
          | l == to = l:p
          | otherwise = go (S.insert l seen) $ queue ++ next l p
