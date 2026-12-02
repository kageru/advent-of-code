import Common
import Data.List (group, sort, sortOn)
import Data.List.Extra (takeEnd)

type Input = [Int]

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day01"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

parse :: String -> Input
parse = map read . lines

part1 :: Input -> Int
part1 = solve $ takeEnd 3

part2 :: Input -> Int
part2 = solve $ take 3

solve :: ([[Int]] -> [[Int]]) -> Input -> Int
solve take = product . map head . take . sortOn length . group . sort

-- tests

testPart1 :: IO ()
testPart1 = checkCases (part1 . parse)
  [ (Fixture "./test/day01", 186276)
  , (Fixture "./inputs/day01", 39288496)
  ]

testPart2 :: IO ()
testPart2 = checkCases (part2 . parse)
  [ (Fixture "./test/day01", 193050)
  , (Fixture "./inputs/day01", 102181716)
  ]
