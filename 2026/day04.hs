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

multiplyCandidates :: [[Color]] -> [Color] -> [[Color]]
multiplyCandidates [] prefix = [prefix]
multiplyCandidates (next:rest) prefix = concat [multiplyCandidates rest (prefix ++ [c]) | c <- next]

candidatesOfLength :: [Color] -> Int -> [[Color]]
candidatesOfLength barcode length = multiplyCandidates [filter (\c -> all (c==) (takeEvery length $ drop i barcode)) alphabet | i <- [0..length-1]] []
  where takeEvery n l = map fst $ filter (\(e, i) -> i `mod` n == 0) $ zip l [0..]

shortestPrefix :: [Color] -> [Color]
shortestPrefix barcode = fromJust $ find (barcode `matches`) $ concatMap (candidatesOfLength barcode) [1.. length barcode]

part1 :: Input -> Int
part1 = sum . map (length . shortestPrefix)

part2 :: Input -> Int
part2 codes = part1 [concat codes]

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
  [ (Literal "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r", 16)
  , (Fixture "./test/day04", 16)
  , (Fixture "./inputs/day04", 1846)
  ]
