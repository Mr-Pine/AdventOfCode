module Day5.RhythmicFactory (solveDay5) where

import Data.Functor (void, ($>))
import Data.Ord (Down (..), comparing)
import Text.Megaparsec ((<|>), some, sepEndBy1, try)
import Text.Megaparsec.Char
import Util
import Data.List.HT (sieve, allEqual)
import Data.Maybe (catMaybes)
import Data.List (tails, sort, nub)
import Text.Megaparsec.Char.Lexer (decimal)
import Data.Char (intToDigit)
import Numeric (showIntAtBase)
import Data.Set (Set, union, fromList, singleton)
import qualified Data.Set as Set

solveDay5 input _ = do
  putStrLn "Day 5 - Rhythmic Factory:"
  actions <- parseOrError actionsParser input
  print actions
  print $ part1 actions
  print $ part2 actions

part1 = sum . nub . sort . map runPresses . (flip concatMap (tails [1..3])) . mapM . const

part2 actions = sum $ findNumbers (singleton 0) mempty
  where
    actions' = map execute actions
    nextNumbers = filter (<=9999) . flip map actions' . flip ($)

    findNumbers :: Set Int -> Set Int -> Set Int
    findNumbers todo seen
      | Set.null todo = seen
      | otherwise =
          let (curr, remaining) = Set.deleteFindMin todo
              newNumbers = Set.filter (`Set.notMember` seen) . fromList $ nextNumbers curr
           in findNumbers (remaining `union` newNumbers) (Set.insert curr seen)

runPresses = foldl (flip execute) 0

data Action = Append Int | Mul Int | Div Int | Replace Int Int | Oct | Drop deriving Show

execute (Append n) = (+ n) . (* 10)
execute (Mul n) = (* n)
execute (Div n) = (`div` n)
execute (Replace a b) = read . map (\x -> if x == intToDigit a then intToDigit b else x) . show
execute Oct = read . flip (showIntAtBase 8 intToDigit) ""
execute Drop = (`div` 10)

actionParser :: Parser Action
actionParser = (char '[') *> actionParser' <* char ']'
  where
    actionParser' :: Parser Action
    actionParser' = (string "oct" $> Oct)
        <|> (string "bksp" $> Drop)
        <|> (Mul <$> (char '*' *> decimal))
        <|> (Div <$> (char '/' *> decimal))
        <|> try (Replace <$> decimal <* string "->" <*> decimal)
        <|> (Append <$> decimal)

actionsParser :: Parser [Action]
actionsParser = actionParser `sepEndBy1` hspace
