{-# LANGUAGE BlockArguments #-}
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
import Control.Monad.ST (runST)
import Data.Foldable (for_)
import Data.Functor (void, (<$>))
import Data.List (elemIndex)
import qualified Data.List.NonEmpty as NE
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import qualified Data.Text as T
import IR
import Logger (Logger (logCallStack, logDebug, logError))
import Text.Megaparsec (MonadParsec (lookAhead, notFollowedBy, parseError, try), ParseErrorBundle (ParseErrorBundle, bundleErrors), SourcePos (sourceColumn), anySingle, choice, errorOffset, getInput, getOffset, manyTill, parse, satisfy, sepBy, setErrorOffset, someTill)
import Text.Megaparsec.Char (char, lowerChar, newline, numberChar, space, string, tab, upperChar)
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
        *> (lookAhead (codeFence *> rawLang) *> rawBlock accumulated_attributes)
        <|> codeBlock accumulated_attributes,
      -- Why lookAhead when checking is fully equivalent to parsing
      try $ thematicBreak accumulated_attributes,
      lookAhead (string ":::") *> containerBlock accumulated_attributes,
      -- try used due to table having a non-trivial structure at the start
      try $ tableBlock accumulated_attributes,
      -- using try due to ambiguity between these and normal text until we've already done some amount of parsing
      try $ footnoteDefinition accumulated_attributes,
      try $ referenceDef accumulated_attributes,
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
  case parse (header' level) "" (fromText $ toText raw) of
    Right ret -> pure ret
    Left (ParseErrorBundle errs _) ->
      let remap err = setErrorOffset (errorOffset err + startOffset) err in parseError $ remap $ NE.head errs
  where
    header' level = do
      text <- inlineContent
      pure $ Heading (H {level, text}) attrs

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
      -- using document for convenience
      (Doc contents) <- document
      pure $ BlockQuote (Q contents) attrs
    bq_line = do
      char '>'
      space
      manyTill anySingle $ lookAhead newline

listBlock :: (Logger m, Characters s) => Attrs -> Parser s m Element
listBlock attrs = do
  error "this is probably fundamentally wrong and needs to be redone to work"
  startOffset <- getOffset
  list_type <- listMarker
  first_item <- list_item_content
  rem_items <- manyTill (listMarker' list_type *> list_item_content) $ lookAhead blockSeparator
  let items = first_item : rem_items
  case parse listBlock' "" $ error "todo: figure out how to take our list of items and put them toegether for easy parsing" of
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
  error "this is also probably fundamentally wrong"
  startOffset <- getOffset
  bullet
  first_item <- task_item
  rem_items <- manyTill (listMarker *> task_item) $ lookAhead blockSeparator
  pure $ TaskList (TL {items = first_item : rem_items}) attrs
  where
    task_item = error "todo"

lowerAlphabet :: [Char]
lowerAlphabet = ['a' .. 'z']

upperAlphabet :: [Char]
upperAlphabet = ['A' .. 'Z']

-- inner parsing of roman numerals done via Gemini due to lazy
romanValue :: Char -> Int
romanValue 'I' = 1
romanValue 'V' = 5
romanValue 'X' = 10
romanValue 'L' = 50
romanValue 'C' = 100
romanValue 'D' = 500
romanValue 'M' = 1000
romanValue _ = 0

romanToInt :: Text -> Int
romanToInt s = runST $ do
  total <- newSTRef 0
  prevVal <- newSTRef 0

  for_ (T.unpack s) $ \char -> do
    let curr = romanValue char
    p <- readSTRef prevVal

    -- If current > previous (e.g., IV), we subtract the previous twice
    if curr > p
      then modifySTRef' total (\t -> t + curr - 2 * p)
      else modifySTRef' total (+ curr)

    writeSTRef prevVal curr

  readSTRef total

upperRoman :: [Char]
upperRoman = "IVXLCDM"

lowerRoman :: [Char]
lowerRoman = T.unpack $ T.toLower $ T.pack upperRoman

-- consumes whitespace as well for convenience in element parser
listMarker :: (Logger m, Characters s) => Parser s m ListType
listMarker = choice [bullet, decimal, try lower_letter, try upper_letter, try lower_roman_numeral, try upper_roman_numeral] <* space
  where
    decimal = do
      num <- choice $ map ($ some numberChar) [try . surroundParen, try . rightParen, point]
      let start_number = Just $ read num
      pure $ Ordered {start_number, style = Just "1"}
    lower_letter :: (Logger m, Characters s) => Parser s m ListType
    lower_letter = do
      letter <- choice $ map ($ lowerChar) [try . surroundParen, try . rightParen, point]
      let start_number = elemIndex letter lowerAlphabet
      pure $ Ordered {start_number, style = Just "a"}
    upper_letter :: (Logger m, Characters s) => Parser s m ListType
    upper_letter = do
      letter <- choice $ map ($ upperChar) [try . surroundParen, try . rightParen, point]
      let start_number = elemIndex letter upperAlphabet
      pure $ Ordered {start_number, style = Just "A"}
    lower_roman_numeral = do
      numeral <- choice $ map ($ some (satisfy (`elem` lowerRoman))) [try . surroundParen, try . rightParen, point]
      let start_number = Just $ romanToInt $ T.toUpper $ toText numeral
      pure $ Ordered {start_number, style = Just "i"}
    upper_roman_numeral = do
      numeral <- choice $ map ($ some (satisfy (`elem` upperRoman))) [try . surroundParen, try . rightParen, point]
      let start_number = Just $ romanToInt $ T.toUpper $ toText numeral
      pure $ Ordered {start_number, style = Just "I"}

    surroundParen :: (Logger m, Characters s) => Parser s m a -> Parser s m a
    surroundParen parser = do
      char '('
      ret <- parser
      char ')'
      space
      pure ret
    rightParen :: (Logger m, Characters s) => Parser s m a -> Parser s m a
    rightParen parser = parser <* char ')' <* space
    point :: (Logger m, Characters s) => Parser s m a -> Parser s m a
    point parser = parser <* char '.' <* space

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
  pure $ Code (C {language, code}) attrs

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
  rem_rows <- manyTill tableRow $ lookAhead blockSeparator
  case prefix of
    Just (header, separator) -> pure $ Table (T {tableCaption = Nothing, tableHead = Just header, tableBody = rem_rows, columnAlignments = Just separator}) attrs
    Nothing -> pure $ Table (T {tableCaption = Nothing, columnAlignments = Nothing, tableHead = Nothing, tableBody = rem_rows}) attrs
  where
    tableSeparatorRow = error "todo" :: Parser s m [Alignment]

tablePrefix :: (Logger m, Characters s) => Parser s m (Maybe (TableRow, [Alignment]))
tablePrefix = error "todo"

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
paragraph attrs = do
  content <- inlineContent
  pure $ Paragraph (P content) attrs

data OpenInline = SquareBracket | CurlyBracket | Paren | Underscore | Asterisk | Backtick Int | Insert | Delete | Highlight | Superscript | Subscript | AngleBracket deriving (Show)

closingInline :: (Logger m, Characters s) => [OpenInline] -> Parser s m OpenInline
closingInline = error "todo"

inlineContent :: (Logger m, Characters s) => Parser s m [InlineText]
inlineContent = inlineContent' []

inlineContent' :: (Logger m, Characters s) => [OpenInline] -> Parser s m [InlineText]
inlineContent' opened = someTill (inlineElement opened) $ lookAhead blockSeparator

inlineElement :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
inlineElement opened =
  choice
    -- spamming try because backtracking is easier than having state for partial parses
    [ try $ image opened,
      try $ Djot.link opened,
      try $ autolink opened,
      try $ verbatim opened,
      try $ emphasis opened,
      try $ highlight opened,
      try $ superscript opened,
      try $ subscript opened,
      try $ insert opened,
      try $ math opened,
      try $ footnoteRef opened,
      try $ linebreak opened,
      try $ symbol opened,
      try $ rawInline opened,
      try $ Djot.span opened,
      try $ inlineAttribute opened,
      plainText
    ]

image :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
image opened = error "todo"

link :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
link opened = error "todo"

autolink :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
autolink opened = error "todo"

verbatim :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
verbatim opened = error "todo"

emphasis :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
emphasis opened = error "todo"

highlight :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
highlight opened = error "todo"

superscript :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
superscript opene = error "todo"

subscript :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
subscript opened = error "todo"

insert :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
insert opened = error "todo"

delete :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
delete = error "todo"

math :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
math opened = error "todo"

footnoteRef :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
footnoteRef opened = error "todo"

linebreak :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
linebreak opened = error "todo"

symbol :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
symbol opened = error "todo"

rawInline :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
rawInline opened = error "todo"

span :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
span opened = error "todo"

inlineAttribute :: (Logger m, Characters s) => [OpenInline] -> Parser s m InlineText
inlineAttribute opened = error "todo"

plainText :: (Logger m, Characters s) => Parser s m InlineText
plainText = error "todo"
