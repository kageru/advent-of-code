import Common
import Control.Monad (unless)
import Data.List (group, sort, sortOn)
import Data.List.Extra (takeEnd)
import Test.Tasty.Ingredients.Basic (testsNames)

type Input = [Int]

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day01"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

parse :: String -> Input
parse = map read . lines

part1 :: Input -> Int
part1 = product . map head . takeEnd 3 . sortOn length . group . sort

part2 :: Input -> Int
part2 = product . map head . take 3 . sortOn length . group . sort

-- tests

test :: IO ()
test = testWith "./test/day01" 186276 193050

testReal :: IO ()
testReal = testWith "./inputs/day01" 39288496 102181716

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
