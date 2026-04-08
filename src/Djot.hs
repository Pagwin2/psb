{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Djot
  ( document,
    metadata,
  )
where

import Control.Applicative (many, optional, some, (<|>))
import Data.Functor (void, (<$>))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import IR
import Logger (Logger (logCallStack, logDebug, logError))
import Text.Megaparsec (MonadParsec (lookAhead, notFollowedBy, parseError, try), ParseErrorBundle (ParseErrorBundle, bundleErrors), SourcePos (sourceColumn), anySingle, choice, errorOffset, getInput, getOffset, manyTill, parse, sepBy, setErrorOffset, someTill)
import Text.Megaparsec.Char (char, newline, space, string, tab)
import Utilities.Parsing

(.>) :: (a -> b) -> (b -> c) -> a -> c
(.>) = flip (.)

metadata :: (Logger m, Characters s) => Parser s m Text
metadata = T.pack <$> many (notFollowedBy (string "---") *> anySingle)

document :: (Logger m, Characters s) => Parser s m Document
document = Doc <$> blockElement mempty `sepBy` blockSeparator

blockElement :: (Logger m, Characters s) => Attrs -> Parser s m Element
-- skip is for blockQuote to allow
blockElement accumulated_attributes =
  choice
    [ lookAhead (char '#') *> header accumulated_attributes,
      lookAhead (char '>') *> blockQuote accumulated_attributes,
      lookAhead listMarker
        *> (lookAhead (bullet *> taskMarker) *> taskListBlock accumulated_attributes)
        <|> listBlock accumulated_attributes,
      lookAhead codeFence
        *> (lookAhead rawLang *> rawBlock accumulated_attributes)
        <|> codeBlock accumulated_attributes,
      -- Why lookAhead when checking is fully equivalent to parsing
      try $ thematicBreak accumulated_attributes,
      lookAhead (string ":::") *> containerBlock accumulated_attributes,
      lookAhead tableRow *> tableBlock accumulated_attributes,
      lookAhead (char '[')
        *> (lookAhead (char '^') *> footnoteDefinition accumulated_attributes)
        <|> referenceDef accumulated_attributes,
      lookAhead (char '{') *> blockAttribute accumulated_attributes,
      paragraph accumulated_attributes
    ]
  where
    rawLang = space *> char '=' *> some (notFollowedBy newline *> anySingle)

header :: (Logger m, Characters s) => Attrs -> Parser s m Element
header attrs = do
  level <- length <$> some (char '#')
  space
  startOffset <- getOffset
  raw <- manyTill anySingle $ lookAhead blockSeparator
  -- second pass for inline elements
  case parse header' "" (fromText $ toText raw) of
    Right ret -> pure ret
    Left (ParseErrorBundle errs _) ->
      let remap err = setErrorOffset (errorOffset err + startOffset) err in parseError $ remap $ NE.head errs
  where
    header' = do
      pure $ Heading (error "todo") attrs

blockQuote :: (Logger m, Characters s) => Attrs -> Parser s m Element
blockQuote attrs = do
  startOffset <- getOffset
  first_line <- bq_line
  lines <- manyTill (newline *> bq_line) $ lookAhead blockSeparator
  let lines' = map toText $ first_line : lines
  case parse blockQuote' "" (fromText $ T.intercalate "\n" lines') of
    Right ret -> pure ret
    Left (ParseErrorBundle errs _) -> do
      logError "Error in blockQuote offset may be off"
      let remap err = setErrorOffset (errorOffset err + startOffset) err
      parseError $ remap $ NE.head errs
  where
    blockQuote' = do
      pure $ BlockQuote (error "todo") attrs
    bq_line = do
      char '>'
      space
      manyTill anySingle $ lookAhead newline

listBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
listBlock attrs = do
  startOffset <- getOffset
  list_type <- listMarker
  first_item <- list_item_content
  rem_items <- manyTill (listMarker *> list_item_content) $ lookAhead blockSeparator
  let items = first_item : rem_items
  case parse listBlock' "" $ error "todo: fiture out how to take our list of items and put them toegether for easy parsing" of
    Right ret -> pure ret
    Left (ParseErrorBundle errs _) -> do
      logError "Error in blockQuote offset may be off"
      let remap err = setErrorOffset (errorOffset err + startOffset) err
      parseError $ remap $ NE.head errs
  where
    list_item_content = error "todo"
    listBlock' = error "todo"

taskListBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
taskListBlock attrs = do
  startOffset <- getOffset
  bullet
  first_item <- task_item
  rem_items <- manyTill (listMarker *> task_item) $ lookAhead blockSeparator
  pure $ TaskList (TL {items = first_item : rem_items}) attrs
  where
    task_item = error "todo"

-- consumes whitespace as well for convenience in element parser
listMarker :: (Logger m, Characters s) => Parser s m ListType
listMarker = choice [bullet, decimal, try letter, roman_numeral] <* space
  where
    decimal = error "todo"
    letter = error "todo"
    roman_numeral = error "todo"

bullet :: (Logger m, Characters s) => Parser s m ListType
bullet = error "todo"

taskMarker :: (Logger m, Characters s) => Parser s m Char
taskMarker = char '[' *> choice (map char " xX") <* char ']' <* space

codeFence :: (Logger m, Characters s) => Parser s m ()
codeFence = void $ string "```"

codeBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
codeBlock attrs = do
  codeFence
  space
  language' <- manyTill anySingle newline
  let language =
        if null language'
          then
            Nothing
          else
            Just $ toText language'
  code <- toText <$> manyTill anySingle codeFence
  pure $ Code $ C {language, code}

blockAttribute :: (Logger m, Characters s) => Attrs -> Parser s m Element
blockAttribute attrs = do
  current <- blockAttribute'
  let attrs' = attrs <> current
  blockElement attrs' <|> error "eof handle"

blockAttribute' :: (Logger m, Characters s) => Parser s m Attrs
blockAttribute' = do
  startOffset <- getOffset
  input <- fromText . toText <$> getInput
  char '{'
  contents <- manyTill anySingle $ char '}'
  case parse blockAttribute'' input $ fromText $ toText contents of
    Right ret -> pure ret
    Left (ParseErrorBundle errs _) ->
      let remap err = setErrorOffset (errorOffset err + startOffset) err in parseError $ remap $ NE.head errs
  where
    blockAttribute'' = error "todo"

blockSeparator :: (Logger m, Characters s) => Parser s m ()
blockSeparator = void $ newline *> newline

referenceDef :: (Logger m, Characters s) => Attrs -> Parser s m Element
referenceDef attrs = do
  char '['
  label <- toText <$> manyTill anySingle (char ']')
  char ':'
  link <- toText <$> manyTill anySingle (lookAhead blockSeparator)
  pure $ ReferenceDefinition $ RD {label, link}

rawBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
rawBlock attrs = do
  Code (C {language = Just format', code = content}) _ <- codeBlock mempty
  let format = T.drop 1 format'
  pure $ RawBlock (RB {format, content}) attrs

thematicBreak :: (Logger m, Characters s) => Attrs -> Parser s m Element
thematicBreak attrs = do
  -- even if there's a more concise way to write this
  -- that way would probably be less readable
  -- \s*[*\-]\s*[*\-]\s*[*\-]\s*([*\-]\s*)*
  -- is more comprehensible than
  -- (\s*[*\-]){3}\s*([*\-]\s*)*
  -- and only mildlylonger
  space
  part
  space
  part
  space
  part
  space
  many (part *> space)
  pure $ HorizontalRule attrs
  where
    part = choice $ map char "*-"

containerBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
containerBlock = containerBlock' 0

containerBlock' :: (Logger m, Characters s) => Int -> Attrs -> Parser s m Element
containerBlock' n attrs = do
  startOffset <- getOffset
  input <- fromText . toText <$> getInput
  let fence = string ":::"
  fence
  space
  div_class <- someTill anySingle newline
  contents <- manyTill anySingle (newline *> fence)
  case parse containerBlock'' input $ fromText $ toText contents of
    Right ret -> pure ret
    Left (ParseErrorBundle errs _) ->
      let remap err = setErrorOffset (errorOffset err + startOffset) err in parseError $ remap $ NE.head errs
  where
    containerBlock'' = error "todo"

tableBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
tableBlock attrs = do
  prefix <- tablePrefix
  rem_rows <- manyTill tableRow blockSeparator
  case prefix of
    Just (header, separator) -> pure $ Table (T {tableCaption = Nothing, tableHead = Just header, tableBody = rem_rows, columnAlignments = Just separator}) attrs
    Nothing -> pure $ Table (T {tableCaption = Nothing, columnAlignments = Nothing, tableHead = Nothing, tableBody = rem_rows}) attrs
  where
    tablePrefix = error "todo" :: Parser s m (Maybe (TableRow, [Alignment]))
    tableSeparatorRow = error "todo" :: Parser s m [Alignment]

tableRow :: (Logger m, Characters s) => Parser s m TableRow
tableRow = do
  char '|'
  cells <- tableCell `sepBy` char '|'
  char '|'
  pure $ TR cells
  where
    tableCell = error "todo"

footnoteDefinition :: (Logger m, Characters s) => Attrs -> Parser s m Element
footnoteDefinition attrs = do
  string "[^"
  label <- toText <$> manyTill anySingle (char ']')
  char ':'
  first_line <- footnoteElement'
  rem_lines <- many footnoteElement
  pure $ Footnote (F {label, content = first_line : rem_lines}) attrs
  where
    footnoteElement' = error "todo"
    footnoteElement = tab *> footnoteElement'

paragraph :: (Logger m, Characters s) => Attrs -> Parser s m Element
paragraph = error "todo"
