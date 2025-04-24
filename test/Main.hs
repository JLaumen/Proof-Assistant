module Main (main) where

import ParserSpec (parserTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "racc-proof-assistant"
      [ parserTests
      ]
