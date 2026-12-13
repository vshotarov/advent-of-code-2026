module Main where

import qualified Common as AOC
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List (minimumBy)
import Data.Ord (comparing)
import Data.Maybe (fromJust)
import Control.Monad (foldM)
import Control.Applicative ((<|>))

main :: IO ()
main = do
    putStrLn "-- Solving day09 --"
    input <- AOC.readInput

    -- Parse
    let parsedInput = parse input
    putStrLn $ "Parsed input: " ++ AOC.truncateString (show parsedInput)

    -- Solve
    let (edgeGrid,allPoints) = (charToEdgeGrid parsedInput, M.keys parsedInput)
        circuitSize = M.size $ M.filter (/='#') parsedInput
        traces = M.keys $ M.filter (/='#') parsedInput
        paths = foldr (uncurry joinPaths)
                      (M.fromList $ map (\p -> (p,p)) allPoints)
                      (M.keys $ M.filter id edgeGrid)
        state = fromJust $ resolve circuitSize (State edgeGrid paths) allPoints
        stateToTime = time . edgeToCharGrid . sGrid
    let answer1 = stateToTime state
    let answer2 = stateToTime . fromJust $ fill circuitSize traces state

    -- Print answers
    putStrLn $ "Part 1: " ++ show answer1
    putStrLn $ "Part 2: " ++ show answer2

type Point = (Int,Int)
type Edge = (Point,Point)
data State = State { sGrid :: M.Map Edge Bool, sPaths :: M.Map Point Point }
           deriving (Show,Eq)

parse :: String -> M.Map Point Char
parse input = M.fromList
            $ concat [[((x,y),c) | (x,c) <- zip [0..] l]
                     | (y,l) <- zip [0..] $ lines input]

resolve :: Int -> State -> [Point] -> Maybe State
resolve _ s [] = Just s
resolve size s@(State g paths) (p:ps)
    | length connected > 2 || M.size edges == 1 = Nothing
    | M.size edges == 2 = do
      s' <- foldM (connect size) s (map (edge p) notConnected)
      resolve size s' (notConnected ++ ps)
    | length connected == 2 =
      resolve size
              (State (foldr (M.delete . edge p) g notConnected) paths)
              (notConnected ++ ps)
    | otherwise = resolve size s ps
  where
    edges = get g p
    connected = M.keys (M.filter id edges)
    notConnected = M.keys (M.filter not edges)

connect :: Int -> State -> Edge -> Maybe State
connect size (State g paths) (a,b)
    | (paths M.! a) /= b = Just (State g' (joinPaths a b paths))
    | closesFull = Just (State g' paths)
    | otherwise = Nothing
  where
    g' = M.insert (a,b) True g
    closesFull = size == (S.size . fromJust . snd $ circuit g' a)

draw :: M.Map Point Char -> String
draw g = concat $ [[M.findWithDefault '#' (x,y) g | x <- [0..maxX]] ++ "\n"
                  | y <- [0..maxY]]
  where (xs,ys) = unzip $ M.keys g
        (maxX,maxY) = (maximum xs, maximum ys)

time :: M.Map Point Char -> Int
time g = sum . M.elems
       $ M.mapWithKey (\k v -> positionFactor k * microseconds v) g
  where microseconds '|' = 2
        microseconds '-' = 3
        microseconds 'F' = 5
        microseconds '7' = 7
        microseconds 'L' = 11
        microseconds 'J' = 13
        microseconds _ = 0
        positionFactor (x,y) = 1 + x*1000 + y

circuit :: M.Map Edge Bool -> Point -> (S.Set Point,Maybe (S.Set Point))
circuit g start = go S.empty [start]
  where go seen [] = (seen,Nothing)
        go seen (p:ps)
          | p `S.member` seen = go seen ps
          | length ns == 2 && all (`S.member` seen) ns =
            (seen, Just $ S.insert p seen)
          | otherwise = go (S.insert p seen) $ ns ++ ps
          where ns = M.keys . M.filter id $ get g p

fill :: Int -> [Point] -> State -> Maybe State
fill size points s@(State g paths)
    | null unsolved = Just s
    | otherwise = case M.keys es' of
        [] -> Nothing
        (e:_) -> try (edge p' e)
  where
    unsolved = [(p,es)| p <- points, let es = M.filter not $ get g p,
                        not $ M.null es]

    (p',es') = minimumBy (comparing (M.size . snd)) unsolved

    try e@(a,b) = (connected >>= fill') <|> (notConnected >>= fill')
      where
        fill' = fill size (map fst unsolved)
        connected = do
          s' <- connect size s e
          resolve size s' [a,b]
        notConnected = resolve size (State (M.delete e g) paths) [a,b]

adjacent :: Point -> [Point]
adjacent (x,y) = [(x-1,y),(x,y-1),(x+1,y),(x,y+1)]

edge :: Point -> Point -> Edge
edge a b = (min a b,max a b)

endpoints :: Edge -> [Point]
endpoints (a,b) = [a,b]

charToEdgeGrid :: M.Map Point Char -> M.Map Edge Bool
charToEdgeGrid charGrid = foldr f M.empty $ M.toList charGrid
  where f (_,'#') acc = acc
        f (p,_) acc = foldr (f' p) acc $ ns p
        ns p = filter ((/='#') . snd)
             $ map (\n -> (n,M.findWithDefault '#' n charGrid)) $ adjacent p

        f' p (n,c) acc
          | (sub n p == (-1,0) && c `elem` "-FL")
         || (sub n p == (0,-1) && c `elem` "|F7")
         || (sub n p == (1, 0) && c `elem` "-7J")
         || (sub n p == (0, 1) && c `elem` "|JL") =
            M.insertWith (||) (edge p n) True acc
        f' p (n,'.') acc = M.insertWith (||) (edge p n) False acc
        f' _ _ acc = acc
        sub (x1,y1) (x2,y2) = (x1-x2,y1-y2)

edgeToCharGrid :: M.Map Edge Bool -> M.Map Point Char
edgeToCharGrid edges = M.fromList . zip points $ map f points
  where points = S.toList . S.fromList . concatMap endpoints $ M.keys edges
        g (a,b) = M.findWithDefault False (edge a b) edges
        f (x,y) | g ((x,y),(x-1,y)) && g ((x,y),(x,y-1)) = 'J'
        f (x,y) | g ((x,y),(x-1,y)) && g ((x,y),(x+1,y)) = '-'
        f (x,y) | g ((x,y),(x-1,y)) && g ((x,y),(x,y+1)) = '7'
        f (x,y) | g ((x,y),(x,y-1)) && g ((x,y),(x+1,y)) = 'L'
        f (x,y) | g ((x,y),(x,y-1)) && g ((x,y),(x,y+1)) = '|'
        f (x,y) | g ((x,y),(x+1,y)) && g ((x,y),(x,y+1)) = 'F'
        f p | M.null $ get edges p = '#'
        f _ = '.'

get :: M.Map Edge Bool -> Point -> M.Map Point Bool
get g p = M.fromList [(n, g M.! e) | n <- adjacent p,
                      let e = edge n p, e `M.member` g]

joinPaths :: Point -> Point -> M.Map Point Point -> M.Map Point Point
joinPaths a b ps = M.insert ca cb $ M.insert cb ca ps
  where ca = ps M.! a
        cb = ps M.! b
