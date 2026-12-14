module Main
    ( main
    ) where

import Test.Tasty (defaultMain, testGroup)

import Syntax.Lexer.LiteralTest qualified as LiteralTest
import Syntax.Parser.DeclarationTest qualified as DeclarationTest
import Syntax.Parser.ExpressionTest qualified as ExpressionTest
import Syntax.Parser.ExternalDeclarationTest qualified as ExternalDeclarationTest
import Syntax.Parser.StatementTest qualified as StatementTest
import Syntax.Parser.TranslationUnitTest qualified as TranslationUnitTest
import Syntax.Parser.TypeNameTest qualified as TypeNameTest

main :: IO ()
main =
    defaultMain $
        testGroup
            "Cverity"
            [ LiteralTest.tests
            , DeclarationTest.tests
            , ExpressionTest.tests
            , ExternalDeclarationTest.tests
            , StatementTest.tests
            , TranslationUnitTest.tests
            , TypeNameTest.tests
            ]
