module Main where

import qualified Common as AOC
import Data.List.Split (splitOn)
import Data.List (tails)
import qualified Data.Map as M
import qualified Data.Set as S

main :: IO ()
main = do
    putStrLn "-- Solving day12 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let size = 1 + (maximum . map fst . M.keys . fst $ parsedInput M.! 'T')
    let answer1 = memoised size parsedInput M.! 'T' M.! (-1) M.! ('L','R')
    let answer2 = "Happy Holidays!"

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

type Point = (Int,Int)
type Grid = M.Map Point Char
type Room = (Grid,Grid)
type Map = M.Map Char Room
type Route = (Char, Char)
type Memo = M.Map Char (M.Map Int (M.Map Route Int))

parse :: String -> Map
parse = M.fromList . map (f . splitOn "\n\n") . splitOn "\n\n\n"
  where
    f [r,rm,mm] | _:c:_ <- dropWhile (/= '"') r = (c, (g rm, g mm))
    f _ = error "bad input"
    g ls = M.fromList
         $ concat [[((x,y),c)
                  | (x,c) <- zip [0..] l] | (y,l) <- zip [0..] (lines ls)]

neighbours :: Point -> [Point]
neighbours (x,y) = [(x-1,y),(x,y-1),(x+1,y),(x,y+1)]

memoised :: Int -> Map -> Memo
memoised size map_ = memo
  where
    mid = size `div` 2
    (dirs,doors) = ("LTRB", [(0,mid),(mid,0),(size-1,mid),(mid,size-1)])
    doorDirMap = M.fromList $ zip doors dirs

    mundane = M.map (collapse . snd) map_
    memo = M.mapWithKey levels mundane
      where levels k lvl8 = M.fromList $ (8,lvl8) : [(lv, paths k lv) | lv <- [7,6..(-1)]]

    paths key level = M.unions . map f $ M.toList doorDirMap
      where f (p,d) = go key level d (filter (/=p) doors) M.empty M.empty [(0,(p,d))]

    go _ _ _ _ best _ [] = best
    go k lv sd goals best seen ((l,(p@(x,y),d)):queue)
      | x < 0 || y < 0 || x >= size || y >= size
      || ((p,d) `M.member` seen && (seen M.! (p,d)) < l) =
        go k lv sd goals best seen queue
      | p `elem` goals =
              go k lv sd goals (case M.lookup (d, doorDirMap M.! p) rec of
                Nothing -> best
                Just l' -> M.insertWith min (sd,doorDirMap M.! p) (l + l') best
              ) seen queue
      | otherwise = go k lv sd goals best (M.insert (p,d) l seen) (queue ++ ns')
      where rec = memo M.! (fst (map_ M.! k) M.! p) M.! (lv+1)
            opp = ((M.fromList $ zip "LTRB" "RBLT") M.!)
            ns' = [(l+1+(rec M.! ab), (n, opp $ snd ab))
                  | (ab,n) <- zip [(d,d') | d' <- "LTRB"]
                                  (neighbours (x,y)),
                    ab `M.member` rec]

bfs :: Grid -> Point -> Point -> Maybe Int
bfs grid start end = go S.empty [(0,start)]
  where
    go _ [] = Nothing
    go seen ((c,p@(x,y)):queue)
      | p `S.member` seen = go seen queue
      | p == end = Just c
      | otherwise = go (S.insert p seen) (queue ++ [(c+1,n) | n <- ns])
      where ns = filter (\p' -> '#' /= M.findWithDefault '#' p' grid)
                        (neighbours (x,y))

collapse :: Grid -> M.Map Route Int
collapse g = M.fromList [ (route,l)
                        | (a,p):rest <- tails doors
                        , (b,q) <- rest
                        , Just l <- [bfs g p q]
                        , route <- [(a,b),(b,a)]]
  where
    size = 1 + maximum [x | (x,0) <- M.keys g]
    mid = size `div` 2
    doors = [('T',(mid,0)),('L',(0,mid)),('R',(size-1,mid)),('B',(mid,size-1))]

draw :: Grid -> String
draw g = concat $ [[M.findWithDefault '#' (x,y) g | x <- [0..maxX]] ++ "\n"
                  | y <- [0..maxY]]
  where (xs,ys) = unzip $ M.keys g
        (maxX,maxY) = (maximum xs, maximum ys)
