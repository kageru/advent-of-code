import Common
import Data.List (elemIndex, sortOn)
import Data.Maybe (fromJust)
import Debug.Trace (traceShowId)
import Data.List.Extra (trim)

type Input = String

parse :: String -> Input
parse = trim

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day02"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

path = "roygbv"
pathLen = length path

index :: Char -> Int
index c = fromJust $ elemIndex c path

distance :: (Char, Char) -> Int
distance (a, b)
  | a == b = pathLen
  | otherwise = (index b - index a) `mod` 6

part1 :: Input -> Int
part1 i = sum $ map distance $ zip ('r' : i) i

part2 :: Input -> Int
part2 = part1 . traceShowId . reverse . sortOn (\c -> fromJust $ elemIndex c "oygbvr")

-- Tests

testPart1 :: IO ()
testPart1 = checkCases (part1 . parse)
  [ (Literal "obbvb", 16)
  , (Literal "roygbv", 11)
  , (Literal "vbgyor", 30)
  , (Literal "vvvvvv", 35)
  , (Fixture "./inputs/day02", 3384)
  ]

testPart2 :: IO ()
testPart2 = checkCases (part2 . parse)
  [ (Literal "rybryb", 32)
  , (Literal "vrvbvg", 33)
  , (Literal "groovyyoyo", 55)
  , (Literal "roygbvroygbvroygbv", 103)
  , (Fixture "./inputs/day02", 0)
  ]
