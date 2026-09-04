module Main (main) where

import qualified Markdown.Parse
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "Parse Tests"
      [ Markdown.Parse.tests
      ]
