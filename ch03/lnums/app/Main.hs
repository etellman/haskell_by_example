module Main (main) where

import Data.Maybe
import NumberLines (numberAllLines, prettyNumberedLines)
import Pad (PadMode (..))
import System.Environment

readLines :: FilePath -> IO [String]
readLines filePath = do
  contents <- readFile filePath
  return (lines contents)

data LineNumberOption
  = ReverseNumbering
  | SkipEmptyLines
  | LeftAlign
  deriving (Eq)

lnOptionFromString :: String -> Maybe LineNumberOption
lnOptionFromString "--reverse" = Just ReverseNumbering
lnOptionFromString "--skip-empty" = Just SkipEmptyLines
lnOptionFromString "--left-align" = Just LeftAlign
lnOptionFromString _ = Nothing

printHelpText :: String -> IO ()
printHelpText msg = do
  putStrLn (msg ++ "\n")
  progName <- getProgName
  putStrLn ("Usage: " ++ progName ++ " <options> <filename>")
  putStrLn "\n"
  putStrLn " Options:"
  putStrLn "   --reverse      - Reverse the numbering"
  putStrLn "   --skip-empty   - Skip numbering empty lines"
  putStrLn "   --left-align   - Use left-aligned line numbers"

parseArguments :: [String] -> (Maybe FilePath, [LineNumberOption])
parseArguments args = case reverse args of
  [] -> (Nothing, [])
  (filename : options) ->
    ( Just filename,
      mapMaybe lnOptionFromString options
    )

main :: IO ()
main = do
  cliArgs <- getArgs
  let (mFilePath, _options) = parseArguments cliArgs
  maybe
    (printHelpText "Missing filename")
    ( \filePath -> do
        fileLines <- readLines filePath
        let numbered = numberAllLines fileLines
            prettyNumbered = prettyNumberedLines PadLeft numbered
        mapM_ putStrLn prettyNumbered
    )
    mFilePath
