module Solutions
  ( runSolution1,
    runSolution2,
  )
where

import           Solutions.Day01
import           Solutions.Day02

runSolution1 :: FilePath -> IO ()
runSolution1 = Solutions.Day01.runSolution

runSolution2 :: FilePath -> IO ()
runSolution2 = Solutions.Day02.runSolution
