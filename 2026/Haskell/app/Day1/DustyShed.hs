module Day1.DustyShed (solveDay1) where

import Text.Megaparsec (sepEndBy, (<|>))
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as Lex
import Util
import Data.List
import Data.Ord (comparing, Down (..))

solveDay1 input _ = do
    putStrLn "Day 1 - DustyShed:"
    ids <- parseOrError idsParser input
    print $ part1 ids
    print $ part2 ids

part1 = product . map (head . snd) . take 3 . sortBy (comparing Data.Ord.Down) . map (\x -> (length x, x)) . group . sort
part2 = product . map (head . snd) . take 3 . sort . map (\x -> (length x, x)) . group . sort

idsParser :: Parser [Int]
idsParser = Lex.decimal `sepEndBy` newline
