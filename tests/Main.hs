module Main (main) where

import qualified Djot.Parse
import qualified Markdown.Parse
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "Parse Tests"
      [ Markdown.Parse.tests,
        Djot.Parse.tests
      ]
