module Main (main) where

import KernelSpec (kernelTests)
import ParserSpec (parserTests)
import ProofSpec (proofTests)
import ReplSpec (replTests)
import SearchSpec (searchTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "racc-proof-assistant"
      [ parserTests,
        kernelTests,
        proofTests,
        replTests,
        searchTests
      ]
