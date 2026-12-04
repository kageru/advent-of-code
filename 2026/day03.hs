import Common
import Data.Vector as V (Vector, fromList, head, (!?))
import Debug.Trace (traceShowId)

type Input = Vector (Vector Char)

main :: IO ()
main = do
  input <- parse <$> readFile "./inputs/day03"
  putStrLn $ "Part 1: " ++ show (part1 input)
  putStrLn $ "Part 2: " ++ show (part2 input)

parse :: String -> Input
parse = fromList . map fromList . lines

checkSquares :: Input -> [Int] -> (Int, Int) -> Int
checkSquares grid rotationOffsets (x, y) = length $ filter isSquare [(xo, yo) | xo <- [1 .. length grid - x], yo <- rotationOffsets]
 where
  isSquare (offsetA, offsetB) = all (Just '#' ==) [grid !? x >>= (!? y) | (x, y) <- 
    [ (x, y)
    , (x + offsetA, y + offsetB)
    , (x + offsetA - offsetB, y + offsetA + offsetB)
    , (x - offsetB, y + offsetA)
    ] ]


solve :: Input -> [Int] -> Int
solve grid rotationOffsets = sum [checkSquares grid rotationOffsets (x, y) | x <- [0 .. length grid - 1], y <- [0 .. length (V.head grid) - 1]]

part1 :: Input -> Int
part1 grid = solve grid [0]

part2 :: Input -> Int
part2 grid = solve grid [0 .. length (V.head grid)]

-- Tests

testPart1 :: IO ()
testPart1 =
  checkCases
    (part1 . parse)
    [
      ( Literal
          ( unlines
              [ "#...#"
              , "....."
              , "....."
              , "....."
              , "#...#"
              ]
          )
      , 1
      )
    ,
      ( Literal
          ( unlines
              [ "#...#"
              , "....."
              , "..#.#"
              , "....."
              , "#.#.#"
              ]
          )
      , 2
      )
    ,
      ( Literal
          ( unlines
              [ ".#..#"
              , "....."
              , "....."
              , ".#..#"
              , "....."
              ]
          )
      , 1
      )
    , (Fixture "./inputs/day03", 300)
    ]

testPart2 :: IO ()
testPart2 =
  checkCases
    (part2 . parse)
    [
      ( Literal
          ( unlines
              [ ".#."
              , "#.#"
              , ".#."
              ]
          )
      , 1
      )
    ,
      ( Literal
          ( unlines
              [ "#..#..#"
              , "......."
              , "......."
              , "#..#..#"
              , "......."
              , "......."
              , "#..#..#"
              ]
          )
      , 6
      )
    ,
      ( Literal
          ( unlines
              [ "..#...."
              , "....#.."
              , ".#....#"
              , "...#..."
              , "#....#."
              , "..#...."
              , "....#.."
              ]
          )
      , 6
      )
    ,
      ( Literal
          ( unlines
              [ "#.###"
              , ".##.#"
              , "##.##"
              , ".#.#."
              , ".##.#"
              ]
          )
      , 5
      )
    ,
      ( Literal
          ( unlines
              [ "#######"
              , "#######"
              , "#######"
              , "#######"
              , "#######"
              , "#######"
              , "#######"
              ]
          )
      , 196
      )
    , (Fixture "./inputs/day03", 1219)
    ]
