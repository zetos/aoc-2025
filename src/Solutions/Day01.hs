module Solutions.Day01 where

import           Data.List
import           Debug.Trace (traceShowId)

--- part 1
parseLocation :: String -> ([Char], [Int]) -> ([Char], [Int])
parseLocation (direction:number) (dirs, ns) = (direction:dirs, read number:ns)

parseSequences :: [String] -> [(Char, Int)]
parseSequences lines =
  let (dirs, nums) = foldr parseLocation ([], []) lines
  in zip dirs nums

countZeros :: [(Char, Int)] -> Int
countZeros = snd . turnDial
  where
    turnDial :: [(Char, Int)] -> (Int, Int)
    turnDial = foldl' aux (50, 0)

    aux :: (Int, Int) -> (Char, Int) -> (Int, Int)
    aux (pos, zeros) (dir, n) =
      let newPos = case dir of
            'L' -> (pos - n + 100) `mod` 100
            'R' -> (pos + n) `mod` 100
            _   -> error "never"
          newZeros = zeros + fromEnum (pos == 0)
      in traceShowId (newPos, newZeros)


runSolution :: FilePath -> IO ()
runSolution path = do
  content <- readFile path
  let l = lines content
      parsedSequence = traceShowId $ parseSequences l
      res = countZeros parsedSequence
  print res
