module Main
    ( main
    ) where

import Test.Tasty (defaultMain, testGroup)

import Syntax.Lexer.LiteralTest qualified as LiteralTest
import Syntax.Parser.DeclarationTest qualified as DeclarationTest
import Syntax.Parser.ExpressionTest qualified as ExpressionTest
import Syntax.Parser.StatementTest qualified as StatementTest
import Syntax.Parser.TypeNameTest qualified as TypeNameTest

main :: IO ()
main =
    defaultMain $
        testGroup
            "Cverity"
            [ LiteralTest.tests
            , DeclarationTest.tests
            , ExpressionTest.tests
            , StatementTest.tests
            , TypeNameTest.tests
            ]
