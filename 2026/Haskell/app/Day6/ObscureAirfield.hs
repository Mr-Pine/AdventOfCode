module Day6.ObscureAirfield (solveDay6) where

import Data.Functor (void, ($>))
import Data.Ord (Down (..), comparing)
import Text.Megaparsec ((<|>), some, sepEndBy1, try, sepBy1)
import Text.Megaparsec.Char
import Util
import Data.List.HT (sieve, allEqual)
import Data.Maybe (catMaybes, fromMaybe, fromJust)
import Data.List (tails, sort, nub)
import Text.Megaparsec.Char.Lexer (decimal)
import Data.Char (intToDigit)
import Numeric (showIntAtBase)
import Data.Set (Set, union, fromList, singleton)
import qualified Data.Set as Set
import Data.Map.Strict (Map, alter, size, keys, (!), filterKeys, assocs)
import qualified Data.Map as Map
import Data.Tuple (swap)
import Data.Foldable (find)
import Debug.Trace (trace)

solveDay6 input isExample = do
  putStrLn "Day 6 - Obscure Airfield:"
  connections <- parseOrError instructionParser input
  let connMap = buildMap connections
  print $ part1 connMap
  let grid = buildGrid connMap
  print $ part2 isExample grid

part1 :: Map Int (Set Int) -> Int
part1 map
    | size map == 0 = error "hmmmmmm"
    | size map == 1 = head $ keys map
    | otherwise = part1 noBorderValues
      where
        border = Set.fromList . Prelude.map fst . filter ((<4) . Set.size . snd) $ Map.assocs map
        noBorderKeys = foldr Map.delete map border
        noBorderValues = Map.map (Set.filter (`Set.notMember` border)) noBorderKeys

part2 :: Bool -> Set ((Int, Int), Int) -> (Int, Int)
part2 isExample grid = if needsAxisSwap then part2 isExample $ Set.map (\(a,b) -> (swap a, b)) grid else
                       if needsXSwap then part2 isExample $ Set.map (\((x,y),b) -> ((-x,y), b)) grid else
                       if needsYSwap then part2 isExample $ Set.map (\((x,y),b) -> ((x,-y), b)) grid else
                       targetCoords
  where
    target1 = if isExample then (11, 20) else (47, 30)
    target2 = if isExample then (10, 22) else (29, 59)
    target3 = if isExample then (12, 20) else (56, 35)
    targetNode = if isExample then 7 else 2026

    targetX12 = fst target2 - fst target1
    targetX13 = fst target3 - fst target1
    targetX23 = fst target3 - fst target2

    targetY12 = snd target2 - snd target1
    targetY13 = snd target3 - snd target1
    targetY23 = snd target3 - snd target2

    targetDeltas = [targetX12, targetX13, targetX23, targetY12, targetY13, targetY23]

    point1 = fst . fromJust . find ((== 1) . snd) $ grid
    point2 = fst . fromJust . find ((== 2) . snd) $ grid
    point3 = fst . fromJust . find ((== 3) . snd) $ grid

    pointX12 = fst point2 - fst point1
    pointX13 = fst point3 - fst point1
    pointX23 = fst point3 - fst point2

    pointY12 = snd point2 - snd point1
    pointY13 = snd point3 - snd point1
    pointY23 = snd point3 - snd point2

    pointDeltas = [pointX12, pointX13, pointX23, pointY12, pointY13, pointY23]

    needsAxisSwap = not . and $ zipWith (==) (map abs pointDeltas) (map abs targetDeltas)
    needsXSwap = not . and . take 3 $ zipWith (==) pointDeltas targetDeltas
    needsYSwap = not . and . drop 3 $ zipWith (==) pointDeltas targetDeltas

    rawTargetCoords = fst . fromJust . find ((== targetNode) . snd) $ grid
    targetCoords = (fst rawTargetCoords - fst point1 + fst target1, snd rawTargetCoords - snd point1 + snd target1)


buildGrid :: Map Int (Set Int) -> Set ((Int, Int), Int)
buildGrid conns = buildGrid' startingNeighbors mempty (Set.singleton ((0,0), startingPoint)) mempty
  where
    (startingPoint, startingNeighbors) = head . Map.assocs . Map.filter ((==2) . Set.size) $ conns

    buildGrid' :: Set Int -> Set Int -> Set ((Int, Int), Int) -> Set ((Int, Int), Int) -> Set ((Int, Int), Int)
    buildGrid' todo nextTodo lastLayer activeLayer | Set.null todo && Set.null nextTodo = lastLayer <> activeLayer
    buildGrid' todo nextTodo lastLayer activeLayer | Set.null todo = buildGrid' nextTodo mempty activeLayer (mempty <> lastLayer)
    buildGrid' todo nextTodo lastLayer activeLayer = buildGrid' ns (newNeighbors <> nextTodo) lastLayer (Set.insert newEntry activeLayer)
      where
        (n, ns) = Set.deleteFindMin todo
        neighbors = conns ! n
        existingNeigbors = Set.filter ((`Set.member` neighbors) . snd) lastLayer
        newNeighbors = Set.filter (not . (`elem` (Set.map snd existingNeigbors))) neighbors

        computeNewCoords [((0,0), _)] = if Set.null activeLayer then (1,0) else (0,1)
        computeNewCoords [((0,y), _)] = (0,y+1)
        computeNewCoords [((x,0), _)] = (x+1,0)
        computeNewCoords [((x1,y1), _), ((x2,y2), _)] = (max x1 x2, max y1 y2)
        newEntry = (computeNewCoords . Set.toList $ existingNeigbors, n)

buildMap :: [Connection] -> Map Int (Set Int)
buildMap conns = (flip addConnections (map swap conns)) $ addConnections mempty conns
  where
    addConnections = foldr (\(a, b) conns -> alter (Just . Set.insert b . fromMaybe mempty) a conns)

type Connection = (Int, Int)

instructionLineParser :: Parser [Connection]
instructionLineParser = map . (,) <$> decimal <* char '-' <*> (decimal `sepBy1` char ',')

instructionParser :: Parser [Connection]
instructionParser = concat <$> (instructionLineParser `sepEndBy1` newline)
