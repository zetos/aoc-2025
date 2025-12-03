module Solutions.Day02 where

import           Data.List
import           Debug.Trace (traceShow, traceShowId)

split :: Char -> String -> [String]
split delim = foldr step [""]
  where
    step c (curr:rest)
      | c == delim = [] : curr : rest
      | otherwise  = (c : curr) : rest

parseSequences :: String -> [(String, String)]
parseSequences = parseRangeTuple . parsedRange . parsedEntry
  where
    parsedEntry :: String -> [String]
    parsedEntry = split ',' -- 11-22,95-115 -> ["11-22","95-115"]

    parsedRange :: [String] -> [[String]]
    parsedRange = map (split '-') -- ["11-22","95-115"] -> [["11","22"],["95","115"]]

    parseRangeTuple :: [[String]] -> [(String, String)]
    parseRangeTuple = map (\x -> (x!!0, x!!1))

    mappedRange :: [String] -> [Int]
    mappedRange = map read

--- part 1
invalidIdsSum :: [(String, String)] -> Int
invalidIdsSum x = sum $ map read invalidIds
  where
    listOfIdRanges = map getRangeOfIds x
    listOfRangesOfInvalidIds = map getInvalidIds listOfIdRanges
    invalidIds = concat listOfRangesOfInvalidIds

getRangeOfIds :: (String, String) -> [String]
getRangeOfIds (l, r) = map (\(x :: Int) -> show x) [read l .. read r]

getInvalidIds :: [String] -> [String]
getInvalidIds ids = [ x | x <- ids, length x `mod` 2 == 0, aux (splitAt (length x `div` 2) x)  ]
  where
    aux (a, b) = a == b

-- part 2
invalidIdsSum' :: [(String, String)] -> Int
invalidIdsSum' x = sum $ map read invalidIds
  where
    listOfIdRanges = map getRangeOfIds x
    listOfRangesOfInvalidIds = map getInvalidIds' listOfIdRanges
    invalidIds = concat listOfRangesOfInvalidIds

isRepeatingPattern :: String -> Bool
isRepeatingPattern s =
  let doubled = s ++ s
      trimmed = drop 1 (init doubled)
  in s `isInfixOf` trimmed && length s > 1

getInvalidIds' :: [String] -> [String]
getInvalidIds' ids = [x | x <- ids, isRepeatingPattern x]
---

runSolution :: FilePath -> IO ()
runSolution path = do
  content <- readFile path
  let parsedSequence = parseSequences content
      part1 = invalidIdsSum parsedSequence
      part2 = invalidIdsSum' parsedSequence
  print part1
  print part2
