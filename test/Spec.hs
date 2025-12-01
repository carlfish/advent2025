import Day01Tests (day01tests)

import Test.HUnit (Test(..), runTestTTAndExit)

main :: IO ()
main = runTestTTAndExit (TestList [ day01tests ])
