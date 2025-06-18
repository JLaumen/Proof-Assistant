module Main (main) where

import KernelSpec (kernelTests)
import ParserSpec (parserTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "racc-proof-assistant"
      [ parserTests,
        kernelTests
      ]
