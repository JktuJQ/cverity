module Main
    ( main
    ) where

import Test.Tasty (defaultMain, testGroup)

import Syntax.Lexer.Literal.BoolTest qualified as BoolTest
import Syntax.Lexer.Literal.CharacterTest qualified as CharacterTest
import Syntax.Lexer.Literal.NullptrTest qualified as NullptrTest
import Syntax.Lexer.Literal.NumberTest qualified as NumberTest
import Syntax.Lexer.Literal.StringTest qualified as StringTest
import Syntax.Parser.ExpressionTest qualified as ExpressionTest

main :: IO ()
main =
    defaultMain $
        testGroup
            "Cverity"
            [ NumberTest.tests
            , CharacterTest.tests
            , StringTest.tests
            , BoolTest.tests
            , NullptrTest.tests
            , ExpressionTest.tests
            ]
