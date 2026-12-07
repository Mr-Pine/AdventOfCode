module Day7.LavaFlows (solveDay7) where

import Data.Functor (void, ($>))
import Data.Ord (Down (..), comparing)
import Text.Megaparsec ((<|>), some, sepEndBy1, try, sepBy1, manyTill)
import Text.Megaparsec.Char
import Util
import Text.Megaparsec.Char.Lexer (decimal, signed)
import qualified Data.Map.Strict as Map
import Data.Array (listArray, (!))

solveDay7 input isExample = do
    putStrLn "Day 7 - Lava Flows:"
    instructions <- parseOrError parseInstructions input
    print $ locate instructions "SHOVEL"

data Instruction = Coordinate (Int, Int) | Offset String (Int,Int) | Halfway String String deriving Show

locate insns = (coordinateList !) . getId
  where
    keyMap = Map.fromList (zip (map fst insns) [0..])
    getId = (keyMap Map.!)

    coordinateList = listArray (0, length insns - 1) $ map (getCoord . snd) insns

    getCoord (Coordinate c) = c
    getCoord (Offset other o) = (fst otherC + fst o, snd otherC + snd o)
      where
        otherC = coordinateList ! getId other
    getCoord (Halfway a b) = ((fst cA + fst cB) `div` 2, (snd cA + snd cB) `div` 2)
      where
        cA = coordinateList ! getId a
        cB = coordinateList ! getId b


parseInstructions :: Parser [(String, Instruction)]
parseInstructions = parseInstruction `sepEndBy1` newline

parseInstruction :: Parser (String, Instruction)
parseInstruction = (,) <$> parseName <* hspace <*> (
        string "is at" *> hspace *> (Coordinate <$> ((,) <$> decimal <* char ',' <*> decimal))
    <|> string "is between" *> hspace *> (Halfway <$> parseName <* hspace <* string "and" <* hspace <*> parseName)
    <|> string "is" *> hspace *> (flip Offset <$> ((,) <$> signedInteger <* char ',' <*> signedInteger) <* hspace <* string "from" <* hspace <*> parseName)
    )
  where
    parseName = some alphaNumChar
    signedInteger = signed space decimal
