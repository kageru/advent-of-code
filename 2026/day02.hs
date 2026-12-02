import Common
import Control.Monad (unless)
import Data.List (elemIndex)
import Data.Maybe (fromJust)
import Debug.Trace (traceShowId)
import Data.List.Extra (trim)

type Input = String

parse :: String -> Input
parse s = 'r' : trim s

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day02"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

distance :: (Char, Char) -> Int
distance (a, b) = succ $ fromJust $ elemIndex b fromA
  where fromA = drop 1 $ dropWhile (a/=) "roygbvroygbv"

part1 :: Input -> Int
part1 i = sum $ map distance $ zip i $ drop 1 i

part2 :: Input -> Int
part2 = undefined

-- Tests

test :: IO ()
test = testWith "./test/day02" 16 0

testReal :: IO ()
testReal = testWith "./inputs/day02" 3384 0

testWith :: FilePath -> Int -> Int -> IO ()
testWith inputFile expected1 expected2 = do
  input <- parse <$> readFile inputFile
  let result1 = part1 input
  putStrLn $ "Part 1: " ++ show result1
  unless (result1 == expected1) $
    ioError (userError ("Part 1: expected " ++ show expected1))
  let result2 = part2 input
  putStrLn $ "Part 2: " ++ show result2
  unless (result2 == expected2) $
    ioError (userError ("Part 2: expected " ++ show expected2))
