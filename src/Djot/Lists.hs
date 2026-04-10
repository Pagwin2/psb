{-# LANGUAGE OverloadedStrings #-}

-- This is written by Gemini barring minor adjustments made manually to fit
-- into the Parsing utilities and logger stuff

module Djot.Lists (List, djotList, TaskList, djotTaskList) where

import Data.Functor (void)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void
import Logger (Logger (logCallStack, logDebug, logError))
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Utilities.Parsing

-- | Djot supports three types of ordered list delimiters.
data Delimiter = Period | RightParen | Enclosed -- e.g., '1.', '1)', '(1)'
  deriving (Show, Eq)

-- | The style of the list marker.
data MarkerStyle
  = Bullet Char -- '*', '-', '+'
  | Decimal Delimiter -- '1'
  | LowerAlpha Delimiter -- 'a'
  | UpperAlpha Delimiter -- 'A'
  | LowerRoman Delimiter -- 'i'
  | UpperRoman Delimiter -- 'I'
  deriving (Show, Eq)

-- | A single item in a list.
data ListItem = ListItem
  { itemStyle :: MarkerStyle,
    itemIndent :: Int, -- Column where the block content starts
    itemContent :: [Text] -- Simplified: usually this would be [Block]
  }
  deriving (Show, Eq)

-- | A full list is a collection of items sharing the exact same MarkerStyle.
data List = List MarkerStyle [ListItem]
  deriving (Show, Eq)

-- | Parses whitespace but does not consume newlines.
sc :: (Logger m, Characters s) => Parser s m ()
sc = hidden (void $ takeWhileP (Just "space") (== ' '))

-- | Parses the punctuation after/around an ordered list number/letter.
-- E.g., takes a parser for the numeral (like `lowerRoman`) and applies delimiters.
orderedDelimiter :: (Logger m, Characters s) => Parser s m a -> Parser s m (a, Delimiter)
orderedDelimiter inner =
  (try (between (char '(') (char ')') inner) >>= \x -> return (x, Enclosed))
    <|> (try (inner <* char ')') >>= \x -> return (x, RightParen))
    <|> (try (inner <* char '.') >>= \x -> return (x, Period))

-- | Parses a bullet marker.
bulletMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
bulletMarker = Bullet <$> oneOf ['*', '-', '+']

-- | Decimals: '1.', '1)', '(1)'
decimalMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
decimalMarker = Decimal . snd <$> orderedDelimiter L.decimal

-- | Lower/Upper Alpha: 'a.', 'A)', etc.
-- (Note: In a full implementation, you must ensure these are single letters)
lowerAlphaMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
lowerAlphaMarker = LowerAlpha . snd <$> orderedDelimiter lowerChar

upperAlphaMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
upperAlphaMarker = UpperAlpha . snd <$> orderedDelimiter upperChar

-- | Lower/Upper Roman
-- Uses a simplified roman numeral regex/parser for illustration.
romanLower :: (Logger m, Characters s) => Parser s m Text
romanLower = toText <$> takeWhile1P (Just "lower roman") (`elem` ['i', 'v', 'x', 'l', 'c', 'd', 'm'])

romanUpper :: (Logger m, Characters s) => Parser s m Text
romanUpper = toText <$> takeWhile1P (Just "upper roman") (`elem` ['I', 'V', 'X', 'L', 'C', 'D', 'M'])

lowerRomanMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
lowerRomanMarker = LowerRoman . snd <$> orderedDelimiter romanLower

upperRomanMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
upperRomanMarker = UpperRoman . snd <$> orderedDelimiter romanUpper

-- | Attempts to parse any valid Djot list marker.
listMarker :: (Logger m, Characters s) => Parser s m MarkerStyle
listMarker =
  choice
    [ bulletMarker,
      decimalMarker,
      lowerRomanMarker, -- Order matters here to prevent 'i.' parsing as LowerAlpha
      lowerAlphaMarker,
      upperRomanMarker,
      upperAlphaMarker
    ]

-- | Parses a single list item.
listItem :: (Logger m, Characters s) => Parser s m ListItem
listItem = do
  -- 1. Grab the current indentation level before the item
  startPos <- L.indentLevel

  -- 2. Parse the marker
  marker <- listMarker

  -- 3. Consume spaces between marker and content (mandatory in Djot)
  void $ some (char ' ')

  -- 4. Find the column where the actual content begins.
  -- Djot relies on this column to group subsequent lines.
  contentPos <- L.indentLevel

  -- 5. Parse the block content based on indentation.
  -- We use `L.indentBlock` or manually grab lines that are indented >= contentPos.
  content <- some (indentedLine contentPos)

  return $ ListItem marker (unPos contentPos) content

-- | Helper to grab a line that respects the item's indentation level.
indentedLine :: (Logger m, Characters s) => Pos -> Parser s m Text
indentedLine minIndent = do
  currentIndent <- L.indentLevel
  if currentIndent >= minIndent
    then do
      line <- takeWhileP (Just "character") (/= '\n')
      void (char '\n') <|> eof
      return $ toText line
    else fail "Line not indented enough for list item"

-- | Parses a complete list by ensuring all subsequent items share the same MarkerStyle.
djotList :: (Logger m, Characters s) => Parser s m List
djotList = do
  firstItem <- listItem
  let style = itemStyle firstItem

  -- Try to parse more items, but ONLY if they have the exact same style.
  restItems <- many (try $ itemWithStyle style)

  return $ List style (firstItem : restItems)

-- | Parses an item only if it matches the expected style.
itemWithStyle :: (Logger m, Characters s) => MarkerStyle -> Parser s m ListItem
itemWithStyle expectedStyle = do
  item <- listItem
  if itemStyle item == expectedStyle
    then return item
    else fail "List marker style mismatch"

-- | Represents the state of the task checkbox.
data TaskStatus = Unchecked | Checked
  deriving (Show, Eq)

-- | A specific list item that is guaranteed to be a task.
data TaskListItem = TaskListItem
  { taskStyle :: MarkerStyle,
    taskIndent :: Int,
    taskStatus :: TaskStatus,
    taskContent :: [Text]
  }
  deriving (Show, Eq)

-- | A list composed entirely of TaskListItems.
data TaskList = TaskList MarkerStyle [TaskListItem]
  deriving (Show, Eq)

-- | Parses the Djot task checkbox and returns its status.
taskCheckbox :: (Logger m, Characters s) => Parser s m TaskStatus
taskCheckbox = do
  void $ char '['
  status <-
    (char ' ' *> pure Unchecked)
      <|> (oneOf ['x', 'X'] *> pure Checked)
  void $ char ']'

  -- Djot requires a space after the checkbox (or a newline if the item is blank)
  void (char ' ') <|> lookAhead (void $ char '\n') <|> eof

  pure status

-- | Parses a single task list item.
taskListItem :: (Logger m, Characters s) => Parser s m TaskListItem
taskListItem = do
  _startPos <- L.indentLevel

  -- 1. Parse the list marker (bullets or ordered)
  marker <- listMarker

  -- 2. Consume mandatory spaces after the marker
  void $ some (char ' ')

  -- 3. Capture the indentation level right HERE.
  -- The '[' of the checkbox dictates the column that subsequent lines must respect.
  contentPos <- L.indentLevel

  -- 4. Parse the mandatory checkbox (if this fails, it's not a task list item)
  status <- taskCheckbox

  -- 5. Parse the content, ensuring continuation lines respect the `contentPos`
  -- (Using the same `indentedLine` helper from the previous parser)
  content <- some (indentedLine contentPos)

  pure $ TaskListItem marker (unPos contentPos) status content

-- | Parses a complete task list, ensuring consistent marker styles.
djotTaskList :: (Logger m, Characters s) => Parser s m TaskList
djotTaskList = do
  firstItem <- taskListItem
  let style = taskStyle firstItem

  restItems <- many (try $ taskItemWithStyle style)

  pure $ TaskList style (firstItem : restItems)

-- | Helper to strictly enforce uniform marker styles across the task list.
taskItemWithStyle :: (Logger m, Characters s) => MarkerStyle -> Parser s m TaskListItem
taskItemWithStyle expectedStyle = do
  item <- taskListItem
  if taskStyle item == expectedStyle
    then pure item
    else fail "Task list marker style mismatch"
