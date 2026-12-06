module Main
    ( main
    ) where

import Test.Tasty (defaultMain, testGroup)

import Syntax.Lexer.LiteralTest qualified as LiteralTest
import Syntax.Parser.ExpressionTest qualified as ExpressionTest

main :: IO ()
main =
    defaultMain $
        testGroup
            "Cverity"
            [ LiteralTest.tests
            , ExpressionTest.tests
            ]
