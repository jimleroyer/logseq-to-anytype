module Main where

import Control.Exception (catch)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Parser (parseDate, parseJournal)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Environment (getArgs)
import System.FilePath (takeBaseName, takeExtension, (</>))
import System.IO (hSetEncoding, stdout, utf8)
import YamlWriter (generateOutputFilename, writePageToFile)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    [] -> processAllJournals
    ["--help"] -> printHelp
    ["-h"] -> printHelp
    _ -> putStrLn "Invalid arguments. Use --help for usage."

printHelp :: IO ()
printHelp =
  putStrLn $
    unlines
      [ "Logseq to Anytype Converter",
        "",
        "Usage: logseq2anytype",
        "",
        "Converts all Logseq journal entries from ./journal/ to ./output/",
        "Each file is converted to Anytype-compatible markdown with YAML frontmatter."
      ]

processAllJournals :: IO ()
processAllJournals = do
  let inputDir = "journal"
  let outputDir = "output"

  -- Create output directory if it doesn't exist
  createDirectoryIfMissing True outputDir

  -- Get all markdown files from journal directory
  files <- listDirectory inputDir
  let mdFiles = filter (\f -> takeExtension f == ".md") files

  if null mdFiles
    then putStrLn "No markdown files found in journal/ directory"
    else do
      putStrLn $ "Found " ++ show (length mdFiles) ++ " journal files"
      putStrLn "Processing..."
      results <- mapM (processJournalFile inputDir outputDir) mdFiles
      let successes = length (filter id results)
      let failures = length mdFiles - successes
      putStrLn ""
      putStrLn $ "Conversion complete: " ++ show successes ++ " successful, " ++ show failures ++ " failed"

processJournalFile :: FilePath -> FilePath -> String -> IO Bool
processJournalFile inputDir outputDir filename = do
  let inputPath = inputDir </> filename
  let outputPath = outputDir </> generateOutputFilename filename

  putStr $ "Processing " ++ filename ++ "... "

  -- Extract date from filename
  let dateFromFile = parseDate (takeBaseName filename)

  case dateFromFile of
    Nothing -> do
      putStrLn "FAILED (invalid date format)"
      return False
    Just date -> do
      -- Read file with UTF-8 encoding to handle special characters
      result <- tryIO $ readFileUTF8 inputPath
      case result of
        Left (err :: IOError) -> do
          putStrLn $ "FAILED (read error: " ++ show err ++ ")"
          return False
        Right content -> do
          -- Parse
          case parseJournal content date of
            Left err -> do
              putStrLn $ "FAILED (" ++ take 100 err ++ ")"
              return False
            Right page -> do
              -- Write
              writePageToFile outputPath page
              putStrLn "OK"
              return True

-- | Read file with UTF-8 encoding (with error handling for invalid UTF-8)
readFileUTF8 :: FilePath -> IO String
readFileUTF8 path = do
  bytes <- BS.readFile path
  let text = TE.decodeUtf8With (\_ _ -> Just '\xFFFD') bytes -- Replace invalid chars with replacement char
  return $ T.unpack text

-- | Handle IO errors
tryIO :: IO a -> IO (Either IOError a)
tryIO action = catch (Right <$> action) (return . Left)
