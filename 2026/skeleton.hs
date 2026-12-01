import Common
import Control.Monad (unless)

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

test :: IO ()
test = testWith "./test/dayXX" 0 0

testReal :: IO ()
testReal = testWith "./inputs/dayXX" 0 0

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
