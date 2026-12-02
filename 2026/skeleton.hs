import Common

type Input = [Int]

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/dayXX"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

parse :: String -> Input
parse = map read . lines

part1 :: Input -> Int
part1 = undefined

part2 :: Input -> Int
part2 = undefined

-- Tests

testPart1 :: IO ()
testPart1 = checkCases (part1 . parse)
  [ (Fixture "./test/dayXX", 0)
  , (Fixture "./inputs/dayXX", 0)
  ]

testPart2 :: IO ()
testPart2 = checkCases (part2 . parse)
  [ (Fixture "./test/dayXX", 0)
  , (Fixture "./inputs/dayXX", 0)
  ]
