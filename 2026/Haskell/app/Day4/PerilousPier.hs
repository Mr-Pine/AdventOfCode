module Day4.PerilousPier (solveDay4) where

import Data.Functor (void)
import Data.Ord (Down (..), comparing)
import Text.Megaparsec ((<|>), some, sepEndBy1)
import Text.Megaparsec.Char
import Util
import Data.List.HT (sieve, allEqual)
import Data.Maybe (catMaybes)
import Data.List (tails)

solveDay4 input _ = do
  putStrLn "Day 4 - Perilous Pier:"
  codes <- parseOrError codesParser input
  print $ part1 codes
  print $ part2 codes

part1 = sum . map minInstructionCount
part2 = minInstructionCount . concat

minInstructionCount code = head . filter validCount $ [1..length code]
  where
    validCount n = and . map (allEqual . catMaybes . sieve n) . take n $ (tails code)

data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Eq)
type QRLine = [Maybe Color]

codesParser :: Parser [QRLine]
codesParser = qrlineParser `sepEndBy1` newline

qrlineParser = some $ (Nothing <$ char '?') <|> (Just <$> colorParser)

colorParser :: Parser Color
colorParser = (Red <$ char 'r') <|> (Orange <$ char 'o') <|> (Yellow <$ char 'y') <|> (Green <$ char 'g') <|> (Blue <$ char 'b') <|> (Violet <$ char 'v')
