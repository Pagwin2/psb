module IR where

import Control.Applicative ((<|>))
import Data.Text

newtype Document = Doc [Element]
  deriving (Show, Eq)

data Element
  = Heading Heading Attrs
  | Code Code Attrs
  | BlockQuote BlockQuote Attrs
  | List List Attrs
  | -- Markdown only, DJOT will produce a RawBlock with an html type
    HTML HTML
  | Paragraph Paragraph Attrs
  | -- to avoid breaking generation when swapping InlineText to Element in Markdown parser
    Transparent [InlineText]
  | HorizontalRule Attrs
  | Table Table Attrs
  | -- Djot :::
    Container [Element] Attrs
  | Footnote Footnote Attrs
  | DefinitionList DefinitionList Attrs
  | RawBlock RawBlock Attrs
  | TaskList TaskList Attrs
  | ReferenceDefinition RefDef
  deriving (Show, Eq)

-- Removed: BlankLine

data Heading = H
  { level :: Int,
    text :: [InlineText]
  }
  deriving (Show, Eq)

data Code = C
  { language :: Maybe Text,
    code :: Text
  }
  deriving (Show, Eq)

newtype BlockQuote = Q [Element] deriving (Show, Eq)

newtype ListItem = LI
  -- children are just more elements
  { content :: [Element] -- Flatten continuations into here
  }
  deriving (Show, Eq)

data ListType = Ordered {start_number :: Maybe Int, style :: Maybe Text} | Unordered {style :: Maybe Text} deriving (Show, Eq)

data List = L
  { list_type :: ListType,
    items :: [ListItem]
  }
  deriving (Show, Eq)

newtype HTML
  = HTMLTag
  { html_content :: Text
  }
  deriving (Show, Eq)

newtype Paragraph = P [InlineText] deriving (Show, Eq)

data InlineText
  = Text Text -- Combined Normal and Escaped
  | Bold [InlineText] Attrs
  | Italic [InlineText] Attrs
  | Crossed [InlineText] Attrs
  | Underlined [InlineText]
  | InlineCode Text Attrs
  | -- TODO: redo this to rename misc_attrs and remove title
    Link
      { linkText :: [InlineText],
        url :: Text,
        title :: Maybe Text,
        misc_attrs :: Attrs
      }
  | ReferenceLink
      { linkText :: [InlineText],
        label :: Text,
        attrs :: Attrs
      }
  | Image
      { altText :: Text,
        url :: Text,
        title :: Maybe Text,
        misc_attrs :: Attrs
      }
  | -- the image equivalent of ReferenceLink, url comes from a RefDef with a
    -- matching label
    ReferenceImage
      { altText :: Text,
        label :: Text,
        attrs :: Attrs
      }
  | -- Markdown only DJOT uses RawInline
    HTMLInline {inline_html_content :: Text}
  | Superscript [InlineText] Attrs
  | Subscript [InlineText] Attrs
  | Highlighted [InlineText] Attrs
  | -- different HTML element than Underlined
    Insert [InlineText] Attrs
  | -- different HTML element than Crossed
    Del [InlineText] Attrs
  | Math Math Attrs
  | FootnoteReference {label :: Text, attrs :: Attrs}
  | Symbol Text
  | RawInline RawInline Attrs
  | Span [InlineText] Attrs
  | LineBreak
  deriving (Show, Eq)

data Attrs = Attrs
  { attrId :: Maybe Text,
    attrClasses :: [Text],
    attrKV :: [(Text, Text)]
  }
  deriving (Show, Eq)

instance Semigroup Attrs where
  a <> b =
    Attrs
      { attrId = b.attrId <|> a.attrId,
        attrClasses = a.attrClasses <> b.attrClasses,
        attrKV = a.attrKV <> b.attrKV
      }

instance Monoid Attrs where
  mempty = Attrs {attrId = Nothing, attrClasses = [], attrKV = []}

data Math
  = InlineLaTeX Text
  | BlockLaTeX Text
  deriving (Show, Eq)

data Alignment = AlignLeft | AlignRight | AlignCenter | AlignDefault
  deriving (Show, Eq, Ord)

data TableCell = TC
  { cellContent :: [InlineText],
    cellAlignment :: Alignment
  }
  deriving (Show, Eq)

newtype TableRow = TR [TableCell] deriving (Show, Eq)

data Table = T
  { tableCaption :: Maybe [InlineText],
    tableHead :: Maybe TableRow,
    tableBody :: [TableRow]
  }
  deriving (Show, Eq)

newtype DefinitionList = DL {items :: [DefinitionItem]} deriving (Show, Eq)

data DefinitionItem = Def
  { defTitle :: [InlineText],
    defContent :: [Element]
  }
  deriving (Show, Eq)

data Footnote = F {label :: Text, content :: [Element]} deriving (Show, Eq)

newtype TaskList = TL {items :: [Task]} deriving (Show, Eq)

data Task = Ta
  { checked :: Bool,
    content :: [Element]
  }
  deriving (Show, Eq)

data RawInline = RI
  { format :: Text,
    content :: Text
  }
  deriving (Show, Eq)

data RawBlock = RB
  { format :: Text,
    content :: Text
  }
  deriving (Show, Eq)

data RefDef = RD
  { label :: Text,
    link :: Text
  }
  deriving (Show, Eq)

-- for processing math
-- https://hackage.haskell.org/package/typst-0.6.1/docs/Typst-Parse.html#v:parseTypst
-- and
-- https://hackage.haskell.org/package/typst-symbols-0.1.7/docs/Typst-Symbols.html
-- are going to be used for handling typst and
-- texmath for latex handling
