module Main (main) where

import           Data.List               (intercalate)
import           System.Environment      (getArgs, getProgName)
import           System.Exit             (exitFailure)
import           System.IO               (hPutStrLn, stderr)
import           Text.Read               (readMaybe)

import           ArtificialNetwork.Parser (parseNetwork)
import           ArtificialNetwork.Solver (solve)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path, inputStr] -> case readMaybe inputStr :: Maybe Int of
      Just input -> do
        contents <- readFile path
        case parseNetwork contents of
          Left err -> do
            hPutStrLn stderr "Parse error:"
            hPutStrLn stderr err
            exitFailure
          Right network ->
            putStrLn (formatList (solve input network))
      Nothing -> dieUsage "input must be an integer"
    _ -> dieUsage "expected exactly two arguments"

dieUsage :: String -> IO a
dieUsage reason = do
  prog <- getProgName
  hPutStrLn stderr ("error: " ++ reason)
  hPutStrLn stderr ("usage: " ++ prog ++ " <network-file> <input-integer>")
  exitFailure

-- | Format as @[1, 2, 3]@ to match the wording in the task description.
formatList :: [Int] -> String
formatList xs = "[" ++ intercalate ", " (map show xs) ++ "]"
