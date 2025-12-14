{-# LANGUAGE OverloadedStrings #-}

module Parser where

import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (Day, defaultTimeLocale, parseTimeM, toGregorian)
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Read (readMaybe)
import Types

type Parser = Parsec Void String

-- | Parse a date from filename in format YYYY_MM_DD
parseDateFromFilename :: String -> Maybe Day
parseDateFromFilename = parseDate

-- Date parsing using the Data.Time module
parseDate :: String -> Maybe Day
parseDate dateStr =
  case break (== '.') dateStr of
    (baseName, _) -> parseTimeM True defaultTimeLocale "%Y_%m_%d" baseName

-- | Parse the entire journal file
parseJournalFile :: String -> Day -> Either (ParseErrorBundle String Void) LogseqPage
parseJournalFile content date = runParser pJournalPage "" content
  where
    pJournalPage = do
      blocks <- many pBlock
      eof
      let tasks = extractTasks blocks
      return $ LogseqPage date "" tasks blocks

    extractTasks :: [Block] -> [Task]
    extractTasks = foldr extractTask []
      where
        extractTask (TaskBlock t) acc = t : acc
        extractTask _ acc = acc

-- | Parse any block (task or text)
pBlock :: Parser Block
pBlock =
  try pTaskBlock
    <|> try pSectionHeader
    <|> try pPlainBullet
    <|> pTextLine

-- | Parse plain bullet lines (starting with - but no status)
pPlainBullet :: Parser Block
pPlainBullet = do
  _ <- string "- "
  notFollowedBy (choice [string "DONE", string "TODO"])
  content <- takeWhile1P (Just "bullet content") (/= '\n')
  _ <- optional eol -- Handle both with newline and EOF
  return $ TextBlock $ "- " ++ content

-- | Parse a section header (line starting with #)
pSectionHeader :: Parser Block
pSectionHeader = do
  _ <- char '#'
  _ <- many (char '#')
  _ <- space1
  content <- takeWhile1P (Just "header content") (/= '\n')
  _ <- optional eol -- Handle both with newline and EOF
  return $ SectionHeader content

-- | Parse a task line with status
pTaskBlock :: Parser Block
pTaskBlock = do
  indentation <- many (oneOf (" \t" :: String))
  statusStr <- choice [string "DONE", string "TODO"]
  _ <- space1
  title <- takeWhile1P (Just "task title") (/= '\n')
  _ <- eol

  -- Skip Logseq metadata lines like "id:: xxx"
  _ <- many (try pLogseqMetadata)

  -- Parse potential LOGBOOK and nested content (both optional)
  logbookContent <- option [] $ try pLogbook
  nestedContent <- many (try pNestedLine)

  let status = case statusStr of
        "DONE" -> Done
        "TODO" -> Todo
        _ -> Todo

  let description = if null nestedContent then Nothing else Just (unlines nestedContent)
  let clocks = extractClocks logbookContent
  let taskId = generateTaskId title

  return $
    TaskBlock $
      Task
        { taskId = taskId,
          taskStatus = status,
          taskTitle = title,
          taskDescription = description,
          taskClocks = clocks
        }

-- | Parse Logseq metadata lines (like "id:: xxx" or "heading:: xxx")
pLogseqMetadata :: Parser String
pLogseqMetadata = do
  _ <- many (char ' ')
  key <- takeWhile1P (Just "metadata key") (/= ':')
  _ <- string "::"
  _ <- space
  value <- takeWhile1P (Just "metadata value") (/= '\n')
  _ <- optional eol
  return $ key ++ ":: " ++ value

-- | Parse LOGBOOK section
pLogbook :: Parser [String]
pLogbook = do
  _ <- string "  :LOGBOOK:"
  _ <- eol
  lines <- manyTill pClockLine (try (string "  :END:"))
  _ <- eol
  return lines

-- | Parse a CLOCK line
pClockLine :: Parser String
pClockLine = do
  _ <- string "  CLOCK: "
  line <- takeWhile1P (Just "clock line") (/= '\n')
  _ <- optional eol -- Handle both with newline and EOF
  return $ "CLOCK: " ++ line

-- | Parse nested bullet lines
pNestedLine :: Parser String
pNestedLine = do
  _ <- string "\t" -- Nested content starts with tab
  line <- takeWhile1P (Just "nested content") (/= '\n')
  _ <- optional eol -- Handle both with newline and EOF
  return line

-- | Parse any text line (non-task, non-section)
pTextLine :: Parser Block
pTextLine = do
  notFollowedBy (try pTaskBlock)
  notFollowedBy (try pSectionHeader)
  notFollowedBy (try pPlainBullet)
  line <- takeWhile1P (Just "text content") (/= '\n')
  _ <- optional eol -- Handle both with newline and EOF
  return $ TextBlock line

-- | Extract clock entries from logbook lines
extractClocks :: [String] -> [ClockEntry]
extractClocks = map parseClockLine
  where
    parseClockLine line =
      case parseClockFormat line of
        Just (start, end, duration) -> ClockEntry start end duration
        Nothing -> ClockEntry "" "" ""

-- | Parse a single CLOCK line
-- Format: CLOCK: [2025-12-02 Tue 19:43:57]--[2025-12-02 Tue 19:43:57] =>  00:00:00
parseClockFormat :: String -> Maybe (String, String, String)
parseClockFormat line =
  case break (== '[') line of
    (_, "") -> Nothing
    (_, rest) ->
      case break (== ']') rest of
        (start, _ : rest2) ->
          case break (== '[') rest2 of
            (_, "") -> Nothing
            (_, rest3) ->
              case break (== ']') rest3 of
                (end, _ : rest4) ->
                  case break (== '>') rest4 of
                    (_, "") -> Nothing
                    (_, rest5) ->
                      let duration = dropWhile (== ' ') (drop 1 rest5)
                       in Just ('[' : start ++ "]", '[' : end ++ "]", duration)
                _ -> Nothing
        _ -> Nothing

-- | Generate a deterministic task ID based on title
generateTaskId :: String -> String
generateTaskId = id -- Placeholder - will be implemented in UUID module

-- | Parse journal file from string
parseJournal :: String -> Day -> Either String LogseqPage
parseJournal content date =
  case parseJournalFile content date of
    Left err -> Left $ errorBundlePretty err
    Right page -> Right page
