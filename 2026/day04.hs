import Common
import Data.List.Extra (allSame)
import Data.Vector (Vector, fromList, (!))

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day04"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

type Input = [Vector Char]

parse :: String -> Input
parse = map fromList . lines

validAtLength :: Vector Char -> Int -> Bool
validAtLength code len = all (allSame . filter (/= '?') . slot) [0 .. len - 1]
 where
  -- If this was Python, we could just `code[offset::len]`
  slot offset = map (code !) [offset, offset + len .. length code - 1]

solveCode :: Vector Char -> Int
solveCode code = head $ filter (validAtLength code) [1 ..]

part1 :: Input -> Int
part1 = sum . map solveCode

part2 :: Input -> Int
part2 = solveCode . mconcat

-- Tests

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
