module Utilities.FilePath where

import Config
import Data.String (IsString (fromString))
import Data.Text (Text)
import qualified Data.Text as T
import Development.Shake.FilePath ((<.>), (</>))
import qualified Development.Shake.FilePath as FP

indexHtmlOutputPath :: FilePath -> FilePath
indexHtmlOutputPath srcPath =
  outputDir </> FP.dropExtension srcPath </> "index.html"

indexHtmlSourcePaths :: FilePath -> [FilePath]
indexHtmlSourcePaths path = map ($ path) [indexHtmlMarkdownSourcePath, indexHtmlDjotSourcePath]

indexHtmlMarkdownSourcePath :: FilePath -> FilePath
indexHtmlMarkdownSourcePath =
  FP.dropDirectory1
    . (<.> "md")
    . FP.dropTrailingPathSeparator
    . FP.dropFileName

indexHtmlDjotSourcePath :: FilePath -> FilePath
indexHtmlDjotSourcePath =
  FP.dropDirectory1
    . (<.> "djot")
    . FP.dropTrailingPathSeparator
    . FP.dropFileName

isMarkdownPost :: FilePath -> Bool
isMarkdownPost path = FP.takeExtension path == ".md"

isDjotPost :: FilePath -> Bool
isDjotPost path = FP.takeExtension path == ".djot"

urlConvert :: FilePath -> Text
urlConvert = T.pack . FP.dropFileName . flip FP.replaceDirectory1 "https://pagwin.xyz"

res_path_handle :: String -> T.Text
res_path_handle = T.pack . yeetTop

yeetTop :: FilePath -> FilePath
yeetTop path = '/' : new_dir </> filename
  where
    new_dir = concat $ drop 1 $ FP.splitPath $ FP.takeDirectory path
    filename = FP.takeFileName path

map_filter :: T.Text -> Bool
map_filter = not . (T.isSuffixOf $ fromString ".map")
