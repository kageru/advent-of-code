import Common
import Data.List (find)
import Data.List.Extra (minimumOn)
import Data.Maybe (fromJust)
import Data.Vector (Vector, fromList, (!))
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day04"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

alphabet = map Color "roygbv"
type Input = [Vector Color]
newtype Color = Color Char
instance Eq Color where
  Color '?' == _ = True
  _ == Color '?' = True
  Color a == Color b = a == b

parse :: String -> Input
parse = map (fromList . map Color) . lines

multiplyCandidates :: [[Color]] -> [Color] -> [[Color]]
multiplyCandidates [] prefix = [prefix]
multiplyCandidates (next : rest) prefix = concat [multiplyCandidates rest (prefix ++ [c]) | c <- next]

candidatesOfLength :: Vector Color -> Int -> [[Color]]
candidatesOfLength barcode len = multiplyCandidates [filter (\c -> all (c ==) $ takeEvery i) alphabet | i <- [0 .. len - 1]] []
  where takeEvery offset = [barcode ! j | j <- [offset, offset + len .. (length barcode - 1)]] 

shortestPrefix :: Vector Color -> [Color]
shortestPrefix barcode = head $ concatMap (candidatesOfLength barcode) [1..]

part1 :: Input -> Int
part1 = sum . map (length . shortestPrefix)

part2 :: Input -> Int
part2 codes = part1 [mconcat codes]

-- Tests

-- just for debugging
instance Show Color where
  show (Color c) = [c]
  showList colors = ([c | Color c <- colors] ++)

testPart1 :: IO ()
testPart1 =
  checkCases
    (part1 . parse)
    [ (Literal "rgbrgbrgbr", 3)
    , (Literal "o??v???y", 5)
    , (Literal "?rv", 2)
    , (Literal "??bg?v??", 4)
    , (Literal "??b?????", 1)
    , (Literal "?????", 1)
    , (Fixture "./inputs/day04", 8048)
    ]

testPart2 :: IO ()
testPart2 =
  checkCases
    (part2 . parse)
    [ (Literal "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r", 16)
    , (Fixture "./test/day04", 16)
    , (Fixture "./inputs/day04", 1846)
    ]
