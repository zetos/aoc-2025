module Solutions.Day01 where

import           Data.List

runSolution :: FilePath -> IO ()
runSolution path = do
  content <- readFile path
  let l = lines content
  print "solutionOne"

