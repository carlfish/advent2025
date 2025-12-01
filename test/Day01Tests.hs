module Day01Tests (day01tests) where

import Test.HUnit (assertEqual, Test(..), (~:), (@=?), test)
import Lib (runFile')
import Day01 (parseSteps, runExample1, runExample2, run1, run2, numClicks)
import TestLib (assertAnswer)

day01tests :: Test
day01tests = TestList $ [ testLoadExampleData ] ++ testNumClicks ++ [testExample1, testLive1, testExample2, testLive2 ]

testLoadExampleData :: Test
testLoadExampleData = "Parses all inputs" ~: assertAnswer parseExampleFile 10
    where parseExampleFile = runFile' "data/day01-eg.txt" parseSteps length

testNumClicks :: [ Test ] 
testNumClicks = (\input -> describe input ~: assertNumClicks input) <$> testInputs
    where
        assertNumClicks (pos, step, clicks) = clicks @=? numClicks pos step
        describe (pos, step, clicks) = "numClicks calculates start: " <> show step <> " step: " <> show pos <> " = clicks: " <> show clicks
        testInputs = [ (0, 100, 1)
                     , (0, 101, 1)
                     , (0, -100, 1)
                     , (0, -101, 1)
                     , (1, 99, 1)
                     , (1, -1, 1)
                     , (1, -2, 1)
                     , (1, 199, 2)
                     , (1, -101, 2)
                     , (50, 49, 0)
                     , (50, -49, 0)
                     ]

testExample1 :: Test
testExample1 = "Properly runs example 1" ~: assertAnswer runExample1 3

testLive1 :: Test
testLive1 = "Properly runs part 1" ~: assertAnswer run1 1165

testExample2 :: Test
testExample2 = "Properly runs example 2" ~: assertAnswer runExample2 6

testLive2 :: Test
testLive2 = "Properly runs part 2" ~: assertAnswer run2 6496