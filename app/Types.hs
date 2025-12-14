{-# LANGUAGE DeriveGeneric #-}

module Types where

import Data.Text qualified as T
import Data.Time (Day)
import GHC.Generics (Generic)

-- Task status
data TaskStatus = Done | Todo
  deriving (Show, Eq, Ord, Generic)

statusToString :: TaskStatus -> String
statusToString Done = "done"
statusToString Todo = "todo"

stringToStatus :: String -> Maybe TaskStatus
stringToStatus "DONE" = Just Done
stringToStatus "TODO" = Just Todo
stringToStatus _ = Nothing

-- Clock entry for time tracking
data ClockEntry = ClockEntry
  { clockStart :: String, -- "[2025-12-02 Tue 19:43:57]"
    clockEnd :: String, -- "[2025-12-02 Tue 19:43:57]"
    clockDuration :: String -- "00:00:00"
  }
  deriving (Show, Eq, Generic)

-- A task with possible nested content
data Task = Task
  { taskId :: String, -- UUID
    taskStatus :: TaskStatus,
    taskTitle :: String,
    taskDescription :: Maybe String, -- Nested bullets as description (optional)
    taskClocks :: [ClockEntry]
  }
  deriving (Show, Eq, Generic)

-- A block of content (could be text, link, section header, etc.)
data Block
  = TextBlock String
  | SectionHeader String
  | TaskBlock Task
  deriving (Show, Eq)

-- A Logseq journal page
data LogseqPage = LogseqPage
  { pageDate :: Day,
    pageFilename :: String,
    pageTasks :: [Task],
    pageBlocks :: [Block]
  }
  deriving (Show, Eq)
