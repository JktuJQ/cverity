module Cverity.Syntax.Lexer.Literal.Number where

import Control.Applicative ((<|>))

import Cverity.Syntax.AST.Expression.Literal (Literal (..))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)
import Cverity.Syntax.Lexer.Literal.Number.Digits (numberBoundary)
import Cverity.Syntax.Lexer.Literal.Number.Floating (floatingConstant)
import Cverity.Syntax.Lexer.Literal.Number.Integer (integerConstant)

numberLiteral :: Parser Literal
numberLiteral = lexeme $ do
    literal <- (FloatingLiteral <$> floatingConstant) <|> (IntegerLiteral <$> integerConstant)
    _ <- numberBoundary
    return literal
