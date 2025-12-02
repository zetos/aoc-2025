module Solutions.Day01 where

import           Data.List
import           Debug.Trace (traceShow, traceShowId)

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
      in (newPos, newZeros)

--- part 2

-- | Count how many times the dial points to zero during all rotations
-- For each rotation, we count zeros hit during the movement (excluding start position)
countClicks :: [(Char, Int)] -> Int
countClicks = snd . turnDial
  where
    turnDial :: [(Char, Int)] -> (Int, Int)
    turnDial = foldl' aux (50, 0)

    aux :: (Int, Int) -> (Char, Int) -> (Int, Int)
    aux (pos, zeros) (dir, n) =
      let (absolutePos, zerosHit) = case dir of
            'L' -> let absolutePos = pos - n
                       first = pos - 1
                       last = absolutePos
                   in (absolutePos, (first `div` 100) - ((last - 1) `div` 100))
            'R' -> let absolutePos = pos + n
                       first = pos + 1
                       last = absolutePos
                   in (absolutePos, (last `div` 100) - ((first - 1) `div` 100))
            _   -> error "never"
          newZeros = zeros + zerosHit
          newDialPos = absolutePos `mod` 100
      in traceShow (dir, n, newDialPos, zerosHit, newZeros) (absolutePos, newZeros)


runSolution :: FilePath -> IO ()
runSolution path = do
  content <- readFile path
  let l = lines content
      parsedSequence = parseSequences l
      part1 = countZeros parsedSequence
      part2 = countClicks parsedSequence
  -- print part1
  print part2
