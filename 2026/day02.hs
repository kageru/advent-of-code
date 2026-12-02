import Common
import Data.List (elemIndex, sortOn)
import Data.List.Extra (trim)
import Data.Maybe (fromJust)
import Data.Ord (Down (Down))

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day02"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

parse :: String -> String
parse = trim

distance :: Char -> Char -> Int
distance a b
  | a == b = 6
  | otherwise = (index b - index a) `mod` 6
 where
  index = fromJust . flip elemIndex "roygbv"

part1 :: String -> Int
part1 i = sum $ zipWith distance ('r' : i) i

part2 :: String -> Int
part2 = part1 . sortOn (Down . fromJust . flip elemIndex "oygbvr")

-- Tests

testPart1 :: IO ()
testPart1 =
  checkCases
    (part1 . parse)
    [ (Literal "obbvb", 16)
    , (Literal "roygbv", 11)
    , (Literal "vbgyor", 30)
    , (Literal "vvvvvv", 35)
    , (Fixture "./inputs/day02", 3384)
    ]

testPart2 :: IO ()
testPart2 =
  checkCases
    (part2 . parse)
    [ (Literal "rybryb", 32)
    , (Literal "vrvbvg", 33)
    , (Literal "groovyyoyo", 55)
    , (Literal "roygbvroygbvroygbv", 103)
    , (Fixture "./inputs/day02", 5587)
    ]
