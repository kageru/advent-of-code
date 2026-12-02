module Common where

import Control.Monad (forM_, unless)
import Data.Tuple.Extra (second)

splitOnce :: Eq a => a -> [a] -> ([a], [a])
splitOnce a = second tail . break (==a)

data TestInput = Fixture FilePath | Literal String
  deriving (Show)

checkCases :: (Eq a, Show a) => (String -> a) -> [(TestInput, a)] -> IO ()
checkCases solve cases = forM_ cases $ \(source, expected) -> do
  raw <- case source of
    Fixture path -> readFile path
    Literal input -> pure input
  let actual = solve raw
  putStrLn $ show source ++ ": " ++ show actual
  unless (actual == expected) $
    ioError (userError ("Expected " ++ show expected))
