module Main
    ( main
    ) where

import Test.Tasty (defaultMain, testGroup)

import Syntax.Lexer.Literal.NumberTest qualified as NumberTest

main :: IO ()
main = defaultMain (testGroup "Cverity" [NumberTest.tests])
