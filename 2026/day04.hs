import Common
import Data.List (find)
import Data.Maybe (fromJust)
import Debug.Trace (traceShowId)
import Data.List.Extra (minimumOn)

type Input = [[Color]]

newtype Color = Color Char

instance Eq Color where
  Color '?' == _ = True
  _ == Color '?' = True
  Color a == Color b = a == b

alphabet = map Color "roygbv"

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day04"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

parse :: String -> Input
parse = map (map Color) . lines

matches :: [Color] -> [Color] -> Bool
matches full candidate = take (length full) (cycle candidate) == full

candidates :: [Color] -> [Color] -> [[Color]]
candidates previous [] = [previous]
candidates previous (Color '?' : next) = thisLevel ++ concatMap (`candidates` next) thisLevel
  where thisLevel = [previous ++  [c] | c <- alphabet]
candidates previous (c:next) = thisLevel : candidates thisLevel next 
  where thisLevel = previous ++ [c]

shortestPrefix :: [Color] -> [Color]
shortestPrefix barcode = minimumOn length $ filter (barcode `matches`) $ candidates [] barcode

part1 :: Input -> Int
part1 = sum . map (length . shortestPrefix)

part2 :: Input -> Int
part2 = undefined

-- Tests

-- just for debugging
instance Show Color where
  show (Color c) = [c]
  showList colors = ([c | Color c <- colors] ++)

testPart1 :: IO ()
testPart1 = checkCases (part1 . parse)
  [ (Literal "rgbrgbrgbr", 3)
  , (Literal "o??v???y", 5)
  , (Literal "?rv", 2)
  , (Literal "??bg?v??", 4)
  , (Literal "??b?????", 1)
  , (Literal "?????", 1)
  , (Fixture "./inputs/day04", 8048)
  ]

testPart2 :: IO ()
testPart2 = checkCases (part2 . parse)
  [ (Fixture "./test/day04", 0)
  , (Fixture "./inputs/day04", 0)
  ]
