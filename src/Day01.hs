module Day01 (parseSteps, runExample1, run1, runExample2, run2, numClicks) where

import qualified Data.Attoparsec.ByteString.Char8 as AP
import Control.Applicative ( Alternative((<|>)) )   
import Lib (Star, onePerLine, runFile')
import Debug.Trace (trace)

type Position = Int
type Positions = [Position]
type Step = Int
type Steps = [Int]

defaultStart :: Position
defaultStart = 50

positions :: Position -> Steps -> Positions
positions = scanl (\p s -> (p + s) `mod` 100)

numClicks :: Position -> Step -> Int
numClicks startPos step = 
    let nextPos = startPos + step
    in abs nextPos `div` 100
        -- one extra if we've rotated left past zero
        + if nextPos <= 0 && startPos /= 0 then 1 else 0

countZeros :: Position -> Steps -> Int
countZeros initialPosition = 
    length . filter (==0) . positions initialPosition

countClicks :: Int -> Steps -> Int
countClicks initialPosition steps = sum $ zipWith numClicks (positions initialPosition steps) steps

-- Parse the input

parseSteps :: AP.Parser Steps
parseSteps = onePerLine step
    where step = (negate <$> (AP.char 'L' *> AP.decimal)) <|> (AP.char 'R' *> AP.decimal)

-- Run the exercises

runExample1 :: Star Int
runExample1 = runFile' "data/day01-eg.txt" parseSteps (countZeros defaultStart)

runExample2 :: Star Int
runExample2 = runFile' "data/day01-eg.txt" parseSteps (countClicks defaultStart)

run1 :: Star Int
run1 = runFile' "data/day01-live.txt" parseSteps (countZeros defaultStart)

run2 :: Star Int
run2 = runFile' "data/day01-live.txt" parseSteps (countClicks defaultStart)