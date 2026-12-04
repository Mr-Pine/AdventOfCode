module Day3.FoggyForest (solveDay3) where

import Data.Array (Array, array, bounds, inRange, indices, listArray, range, (!))
import Data.Functor (void)
import Data.List
import Data.Ord (Down (..), comparing)
import Text.Megaparsec (eof, manyTill, sepEndBy, some, (<|>))
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as Lex
import Text.ParserCombinators.ReadP (many1)
import Util

solveDay3 input _ = do
  putStrLn "Day 3 - Foggy Forest:"
  forest' <- parseOrError forestParser input
  let forest = forestArray forest'
  print $ part1 forest
  print $ part2 forest

type Forest = Array (Int, Int) ForestPlot

part1 = combined False
part2 = combined True

uncurry3 f (a,b,c) = f a b c

combined :: Bool -> Forest -> Int
combined allowRot forest = length $ filter (uncurry3 (hasSquare forest)) squareOptions
  where
    potentialIndices = indices forest
    maxSideLength = fst . snd $ bounds forest

    squareOptions =
      if allowRot
        then
          [(idx, len, rot) | idx <- potentialIndices, len <- [1 .. maxSideLength], rot <- [0 .. len - 1]]
        else
          [(idx, len, 0) | idx <- potentialIndices, len <- [1 .. maxSideLength]]

hasSquare array pos size rotation = allInBounds && all ((== Tree) . (array !)) corners
  where
    corners = squareCorners pos size rotation
    allInBounds = all (inRange (bounds array)) corners

squareCorners topLeft size rot = [topLeft, topRight, bottomLeft, bottomRight]
  where
    (x, y) = topLeft
    axisAligned = size - rot
    offAxis = rot
    topRight = (x + axisAligned, y + offAxis)
    bottomLeft = (x - offAxis, y + axisAligned)
    bottomRight = (x + axisAligned - offAxis , y + offAxis + axisAligned)

forestArray forest = array ((0, 0), (length (head forest) - 1, length forest - 1)) (indicise forest)
  where
    indicise :: [[b]] -> [((Int, Int), b)]
    indicise = concat . zipWith (\x -> map (\(a, b) -> ((a, x), b))) [0 ..] . map (zip [0 ..])

data ForestPlot = Tree | Empty deriving (Eq, Show)

forestParser :: Parser [[ForestPlot]]
forestParser = some plotParser `sepEndBy` newline

plotParser :: Parser ForestPlot
plotParser = (Tree <$ char '#') <|> (Empty <$ char '.')
