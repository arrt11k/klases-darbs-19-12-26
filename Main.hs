-- Haskell, monads and data
-- Program asks questions and checks if a creature is a mammal.
-- Mammal features are read from the file mammals.txt

module Main where

import Data.Char (toLower)
import Data.Maybe (mapMaybe)
import System.IO

data Feature = Feature
  { name     :: String
  , question :: String
  , answer   :: Bool    -- what a mammal would answer
  } deriving Show

answers :: [(String, Bool)]
answers = [("y", True), ("yes", True), ("n", False), ("no", False)]

parseAnswer :: String -> Maybe Bool
parseAnswer s = lookup (map toLower (filter (`notElem` " \r") s)) answers

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])       -> [a]
  (a, _ : rest) -> a : splitOn c rest

-- one line of the file: name;question;yes/no
parseLine :: String -> Maybe Feature
parseLine line = case splitOn ';' line of
  [n, q, a] -> do
    ans <- parseAnswer a
    return (Feature n q ans)
  _ -> Nothing

-- (a, b) -> Maybe a
-- returns the feature if the answer is not like a mammal's
failedCheck :: (Feature, Bool) -> Maybe Feature
failedCheck (f, a) = if a == answer f then Nothing else Just f

ask :: String -> IO Bool
ask q = do
  putStr (q ++ " (y/n): ")
  hFlush stdout
  s <- getLine
  case parseAnswer s of
    Just a  -> return a
    Nothing -> do
      putStrLn "Please answer y or n"
      ask q

askFeature :: Feature -> IO (Feature, Bool)
askFeature f = do
  a <- ask (question f)
  return (f, a)

play :: [Feature] -> IO ()
play features = do
  putStr "Creature name: "
  hFlush stdout
  creature <- getLine
  results <- mapM askFeature features
  let failed = mapMaybe failedCheck results
  if null failed
    then putStrLn (creature ++ " is a mammal!")
    else do
      putStrLn (creature ++ " is not a mammal. Failed checks:")
      mapM_ (\f -> putStrLn ("  - " ++ question f)) failed
  again <- ask "Play again?"
  if again then play features else putStrLn "Bye!"

main :: IO ()
main = do
  content <- readFile "mammals.txt"
  let features = mapMaybe parseLine (lines content)
  if length features < 5
    then putStrLn "Error: mammals.txt must have at least 5 features"
    else do
      putStrLn ("Loaded " ++ show (length features) ++ " features")
      play features
