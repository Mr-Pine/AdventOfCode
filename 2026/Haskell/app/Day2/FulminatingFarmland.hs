module Day2.FulminatingFarmland (solveDay2) where

import Data.Functor (void)
import Data.List
import Data.Ord (Down (..), comparing)
import Debug.Trace (trace)
import Text.Megaparsec (eof, many, manyTill, sepEndBy, (<|>))
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as Lex
import Util

solveDay2 input _ = do
  putStrLn "Day 2 - Fulminating Farmland:"
  targets <- parseOrError waypointsParser input
  print $ part1 targets allWaypoints
  print $ part2 targets allWaypoints

part1 :: (Eq a) => [a] -> [a] -> Int
part1 = part1' []
  where
    part1' taken todos@(t : ts) waypoints@(w : ws)
      | t == w = part1' (t : taken) ts ws
      | otherwise = part1' (w : taken) todos ws
    part1' taken [] _ = length taken

part2 todos wps = part2' [] (sortTodos wps todos) wps
  where
    part2' taken todos@(t : ts) waypoints@(w : ws)
      | t == w = part2' (t : taken) (sortTodos ws ts) ws
      | otherwise = part2' (w : taken) todos ws
    part2' taken [] _ = length taken

    sortTodos waypoints = sortBy (comparing (negate . nextStepDistance waypoints))

nextStepDistance :: Eq a => [a] -> a -> Int
nextStepDistance waypoints target = part1 [target] waypoints

allWaypoints = drop 1 $ cycle [Red, Orange, Yellow, Green, Blue, Violet]

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Eq)

waypointsParser :: Parser [Waypoint]
waypointsParser = manyTill waypointParser (void newline <|> eof)

waypointParser :: Parser Waypoint
waypointParser = (Red <$ char 'r') <|> (Orange <$ char 'o') <|> (Yellow <$ char 'y') <|> (Green <$ char 'g') <|> (Blue <$ char 'b') <|> (Violet <$ char 'v')
