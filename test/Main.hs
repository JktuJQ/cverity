module Main
    ( main
    ) where

import Test.Tasty (defaultMain, testGroup)

import Syntax.Lexer.Literal.CharacterTest qualified as CharacterTest
import Syntax.Lexer.Literal.NumberTest qualified as NumberTest
import Syntax.Lexer.Literal.StringTest qualified as StringTest

main :: IO ()
main = defaultMain (testGroup "Cverity" [NumberTest.tests, CharacterTest.tests, StringTest.tests])
