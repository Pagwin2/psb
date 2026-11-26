{-# LANGUAGE OverloadedStrings #-}

module HTML (compileToHTML) where

import Data.Char (isAlphaNum, toLower)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import IR

escapeChar :: Char -> T.Text
escapeChar '<' = "&lt;"
escapeChar '>' = "&gt;"
escapeChar '"' = "&quot;"
escapeChar '\'' = "&#39;"
escapeChar '&' = "&amp;"
escapeChar c = T.singleton c

-- not effiecient, main optimization would be to have unpack go to
-- some haskell vector or array impl rather than the list impl
escapeText :: T.Text -> T.Text
escapeText = T.concat . map escapeChar . T.unpack

genHeaderId :: Heading -> T.Text
genHeaderId header =
  T.concat
    [ " id=\"",
      T.map (toLower . textSub) $
        T.strip $
          T.filter (\c -> isAlphaNum c || c == ' ') $
            serializeInlineToHTML header.text,
      "\" "
    ]
  where
    textSub ' ' = '-'
    textSub c = c

tshow :: (Show s) => s -> T.Text
tshow = T.pack . show

compileToHTML :: Document -> T.Text
compileToHTML (Doc elements) = T.concat $ map elementToHTML elements

elementsToHTML :: [Element] -> T.Text
elementsToHTML = T.concat . map elementToHTML

spaceSep :: [T.Text] -> T.Text
spaceSep = T.intercalate " "

elementToHTML :: Element -> T.Text
elementToHTML (Heading header attrs) = T.concat ["<h", tshow header.level, headerAttrs header attrs, ">", serializeInlineToHTML header.text, "</h", tshow header.level, ">"]
--
elementToHTML (Code code_block attrs) = T.concat ["<pre class=\"sourceCode ", language, "\" ", handleAttrs attrs, "><code class=\"sourceCode ", language, "\">", escapeText code_block.code, "</code>", "</pre>"]
  where
    language = fromMaybe "" code_block.language
elementToHTML (BlockQuote (Q elems) attrs) = T.concat ["<blockquote ", handleAttrs attrs, ">", elementsToHTML elems, "</blockquote>"]
elementToHTML (List (L {list_type = Ordered {start_number, style}, items}) attrs) = spaceSep ["<ol", maybe "" handleStart start_number, maybe "" handleStyle style, ">", generateLiElems items, "</ol>"]
elementToHTML (List (L {list_type = Unordered {style}, items}) attrs) = spaceSep ["<ul", maybe "" handleStyle style, ">", generateLiElems items, "</ul>"]
elementToHTML (HTML (HTMLTag {html_content})) = html_content
elementToHTML (Paragraph (P snippets) attrs) = spaceSep ["<p", handleAttrs attrs, ">", serializeInlineToHTML snippets, "</p>"]
elementToHTML (Transparent snippets) = serializeInlineToHTML snippets
elementToHTML (HorizontalRule attrs) = "<hr " <> handleAttrs attrs <> ">"
elementToHTML (Table table attrs) = "<table " <> handleAttrs attrs <> ">" <> (generateHeader $ table.tableHead) <> (T.concat $ map generateRow table.tableBody) <> "</table>"
elementToHTML (Container elems attrs) = "<div" <> handleAttrs attrs <> ">" <> elementsToHTML elems <> "</div>"
elementToHTML (DefinitionList (DL {items}) attrs) = spaceSep ["<dl", handleAttrs attrs, ">", generateDlElems items,"</dd>"]
-- attributes are tossed here, there's no way to know what to do with them in the case of HTML, other formats can decide differently though
elementToHTML (RawBlock (RB {format, content}) _) = case format of
    "html" -> content
    unknown -> T.concat ["<div class=\"unexpected-raw-block-format\">", content, "</div>"]
elementToHTML (TaskList (TL items) attrs) = "<ul" <> handleAttrs attrs <> ">" <> (T.concat $ map generateTaskItem items) <> "</ul>"
elementToHTML (Footnote _ _) = error "TODO: Footnote"

handleStyle :: T.Text -> T.Text
handleStyle style = T.concat ["type=\"", style, "\""]

handleStart :: Int -> T.Text
handleStart start = T.concat ["start=\"", T.show start, "\""]

handleAttrs :: Attrs -> T.Text
handleAttrs Attrs {attrId, attrClasses, attrKV} =
  spaceSep
    [ maybe "" (\id -> "id=\"" <> id <> "\"") attrId,
      "class=\"" <> T.intercalate " " attrClasses <> "\"",
      T.intercalate " " $ map (\(key, val) -> key <> "=\"" <> val <> "\"") attrKV
    ]

headerAttrs :: Heading -> Attrs -> T.Text
headerAttrs header Attrs {attrId, attrClasses, attrKV} =
  spaceSep
    -- id is overcomplicated due to header having id logic written I don't wanna bother with
    [ maybe (genHeaderId header) (\id -> "id=\"" <> id <> "\"") attrId,
      "class=\"" <> T.intercalate " " attrClasses <> "\"",
      T.intercalate " " $ map (\(key, val) -> key <> "=\"" <> val <> "\"") attrKV
    ]

generateLiElems :: [ListItem] -> T.Text
generateLiElems [] = ""
generateLiElems (element : remainder) =
  T.concat
    [ "<li>",
      elementsToHTML element.content,
      "</li>",
      generateLiElems remainder
    ]

generateDlElems :: [DefinitionItem] -> T.Text
generateDlElems [] = ""
generateDlElems (Def {defTitle, defContent} : remainder) = 
    T.concat
        [ "<dt>", serializeInlineToHTML defTitle, "</dt>",
        "<dd>", elementsToHTML defContent, "</dd>"]

generateTaskItem :: Task -> T.Text
generateTaskItem (Ta {checked, content}) = T.concat ["<li> <input type=\"checkbox\"", if checked then "checked=\"\"" else "",">",elementsToHTML content,"</li>"]

generateHeader :: Maybe TableRow -> T.Text
generateHeader (Nothing) = ""
generateHeader (Just (TR header)) = "<tr>" <> T.concat (map (generateCell "th") header)<> "</tr>"

generateRow :: TableRow -> T.Text
generateRow (TR row) = "<tr>" <> T.concat (map (generateCell "td") row)<> "</tr>"

generateCell :: T.Text -> TableCell -> T.Text
generateCell elem (TC {cellContent, cellAlignment}) = spaceSep ["<", elem, handleTableAlign cellAlignment, ">", serializeInlineToHTML cellContent, "</", elem, ">"]

handleTableAlign :: Alignment -> T.Text
handleTableAlign AlignLeft = "style=\"text-align: left;\""
handleTableAlign AlignRight = "style=\"text-align: right;\""
handleTableAlign AlignCenter = "style=\"text-align: center;\""
handleTableAlign AlignDefault = ""

standardInline :: T.Text -> Attrs -> [InlineText] -> [InlineText] -> T.Text
standardInline tag attrs elems remaining = spaceSep ["<"<>tag, handleAttrs attrs, serializeInlineToHTML elems, "</"<> tag <>">", serializeInlineToHTML remaining]

serializeInlineToHTML :: [InlineText] -> T.Text
serializeInlineToHTML [] = ""
serializeInlineToHTML (Text t : remaining) = escapeText t <> serializeInlineToHTML remaining
serializeInlineToHTML ((Bold elems attrs) : remaining) = standardInline "b" attrs elems remaining
serializeInlineToHTML ((Italic elems attrs) : remaining) = standardInline "i" attrs elems remaining 
serializeInlineToHTML ((Crossed elems attrs) : remaining) = standardInline "s" attrs elems remaining 
serializeInlineToHTML ((Superscript elems attrs) : remaining) = standardInline "sup" attrs elems remaining 
serializeInlineToHTML ((Subscript elems attrs) : remaining) = standardInline "sub" attrs elems remaining
serializeInlineToHTML ((Highlighted elems attrs) : remaining) = standardInline "mark" attrs elems remaining
serializeInlineToHTML ((Insert elems attrs) : remaining) = standardInline "ins" attrs elems remaining
serializeInlineToHTML ((Del elems attrs): remaining) = standardInline "del" attrs elems remaining
-- looks like standardInline but it isn't due to `escapeText` instead of `serializeInlineToHTML`
serializeInlineToHTML ((InlineCode code attrs) : remaining) = spaceSep ["<code", handleAttrs attrs, ">", escapeText code, "</code>", serializeInlineToHTML remaining]
serializeInlineToHTML (Link {linkText, url, title, misc_attrs} : remaining) = T.concat ["<a href=\"", url, "\" ", handleAttrs misc_attrs, maybe "" (\t -> T.concat [" title=\"", escapeText t, "\""]) title, ">", serializeInlineToHTML linkText, "</a>", serializeInlineToHTML remaining]
serializeInlineToHTML (Image {altText, url, title, misc_attrs} : remaining) = T.concat ["<img src=\"", url, "\" alt=\"", escapeText altText, "\" ", maybe "" (\t -> T.concat ["title=\"", escapeText t, "\" "]) title, handleAttrs misc_attrs, ">", serializeInlineToHTML remaining]
serializeInlineToHTML (HTMLInline {inline_html_content} : remaining) = inline_html_content <> serializeInlineToHTML remaining
serializeInlineToHTML ((RawInline (RI {format, content}) attrs) : remaining) = case format of
    "html" -> content <> serializeInlineToHTML remaining
    other -> "<span class=\"unexpected-raw-block-format\">" <> content <> "</span>" <> serializeInlineToHTML remaining
serializeInlineToHTML ((Span elems attrs) : remaining) = "<span" <> handleAttrs attrs <> ">" <> serializeInlineToHTML elems <> "</span>" <> serializeInlineToHTML remaining
serializeInlineToHTML ((Symbol _) : remaining) = error "TODO: Symbol"
serializeInlineToHTML ((Math _ _) : remaining) = error "TODO: Math"
serializeInlineToHTML ((FootnoteReference {}) : remaining) = error "TODO: Footnote Ref"
