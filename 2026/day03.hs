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

checkSquares :: Input -> (Int, Int) -> Int
checkSquares grid (x, y) = length $ filter isSquare [1 .. (length grid - x)]
 where
  isSquare offset = all (Just '#' ==) [get x y | x <- [x, x + offset], y <- [y, y + offset]]
  get x y = grid !? x >>= (!? y)

checkSquares2 :: Input -> (Int, Int) -> Int
checkSquares2 grid (x, y) = length $ filter isSquare [(xo, yo) | xo <- [1 .. (length grid - x)], xo + x < length grid, yo <- [1 .. (length (V.head grid) - y)], y + xo + yo < length (V.head grid)]
 where
  isSquare (offsetA, offsetB) = all (Just '#' ==) [get p | p <- [(x, y), (x + offsetA, y + offsetB), (x + offsetA - offsetB, y + offsetA + offsetB), (x - offsetB, y + offsetA)]]
  get (x, y) = grid !? x >>= (!? y)

part1 :: Input -> Int
part1 grid = sum [checkSquares grid (x, y) | x <- [0 .. xlimit], y <- [0 .. ylimit]]
 where
  xlimit = length grid - 1
  ylimit = length (V.head grid) - 1

part2 :: Input -> Int
part2 grid = sum [checkSquares2 grid (x, y) + checkSquares grid (x, y) | x <- [0 .. xlimit], y <- [0 .. ylimit]]
 where
  xlimit = length grid - 1
  ylimit = length (V.head grid) - 1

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
