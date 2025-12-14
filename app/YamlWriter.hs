{-# LANGUAGE OverloadedStrings #-}

module YamlWriter where

import Data.ByteString qualified as BS
import Data.List (intercalate)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (defaultTimeLocale, formatTime, toGregorian)
import System.FilePath (replaceExtension, takeBaseName)
import Types
import UuidGen

-- | Generate Anytype-compatible markdown with YAML frontmatter
generateAnytypeMarkdown :: LogseqPage -> String
generateAnytypeMarkdown page =
  let (year, month, day) = toGregorian (pageDate page)
      dateStr = printf "%04d-%02d-%02d" year month day
      frontmatter = generateFrontmatter page dateStr
      content = generateContent page
   in frontmatter ++ "\n\n" ++ content

-- | Helper for string formatting (printf-like)
-- Takes format string "%04d-%02d-%02d" and year, month, day
printf :: String -> Integer -> Int -> Int -> String
printf fmt y m d =
  let yearStr = padZero4 (show y)
      monthStr = padZero (show m)
      dayStr = padZero (show d)
      step1 = replaceFirst "%04d" yearStr fmt
      step2 = replaceFirst "%02d" monthStr step1
      step3 = replaceFirst "%02d" dayStr step2
   in step3
  where
    padZero s = if length s < 2 then '0' : s else s
    padZero4 s = if length s < 4 then replicate (4 - length s) '0' ++ s else s
    replaceFirst _ _ [] = []
    replaceFirst old new str
      | take (length old) str == old = new ++ drop (length old) str
      | otherwise = head str : replaceFirst old new (tail str)

-- | Generate YAML frontmatter
generateFrontmatter :: LogseqPage -> String -> String
generateFrontmatter page dateStr =
  let title = "Journal - " ++ dateStr
      taskIds = map taskId (pageTasks page)
   in unlines
        [ "---",
          "type: Logseq Page",
          "date: " ++ dateStr,
          "title: " ++ title,
          "created: " ++ dateStr,
          case taskIds of
            [] -> "tasks: []"
            _ -> "tasks:\n" ++ unlines (map ("  - " ++) taskIds),
          "---"
        ]

-- | Generate markdown content from blocks
generateContent :: LogseqPage -> String
generateContent page = unlines (map blockToMarkdown (pageBlocks page))

-- | Convert a block to markdown
blockToMarkdown :: Block -> String
blockToMarkdown (TextBlock text) = text
blockToMarkdown (SectionHeader header) = "## " ++ header
blockToMarkdown (TaskBlock task) = taskToMarkdown task

-- | Convert a task to markdown
taskToMarkdown :: Task -> String
taskToMarkdown task =
  let statusStr = case taskStatus task of
        Done -> "[x]"
        Todo -> "[ ]"
      titleLine = "- " ++ statusStr ++ " " ++ taskTitle task ++ " (id: " ++ taskId task ++ ")"
      clockLines =
        if null (taskClocks task)
          then ""
          else "\n" ++ unlines (map clockToMarkdown (taskClocks task))
      descLines = case taskDescription task of
        Nothing -> ""
        Just desc -> "\n" ++ desc
   in titleLine ++ clockLines ++ descLines

-- | Convert a clock entry to markdown
clockToMarkdown :: ClockEntry -> String
clockToMarkdown clock =
  "  - Clock: " ++ clockStart clock ++ " -> " ++ clockEnd clock ++ " (" ++ clockDuration clock ++ ")"

-- | Generate output filename
generateOutputFilename :: String -> String
generateOutputFilename inputFilename =
  let baseName = takeBaseName inputFilename
   in replaceExtension baseName ".md"

-- | Write page to file
writePageToFile :: FilePath -> LogseqPage -> IO ()
writePageToFile outputPath page = do
  let markdown = generateAnytypeMarkdown page
  -- Use ByteString with UTF-8 encoding to handle all Unicode characters including composite emoji
  BS.writeFile outputPath (TE.encodeUtf8 (T.pack markdown))
  putStrLn $ "Written to: " ++ outputPath
