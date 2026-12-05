module Cverity.Syntax.Lexer.Literal.Number
    ( number
    ) where

import Control.Applicative ((<|>))

import Cverity.Syntax.AST.Literal (Literal (..))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)
import Cverity.Syntax.Lexer.Literal.Number.Digits (numberBoundary)
import Cverity.Syntax.Lexer.Literal.Number.Floating (floating)
import Cverity.Syntax.Lexer.Literal.Number.Integer (integer)

number :: Parser Literal
number = lexeme $ do
    literal <- (FloatingLiteral <$> floating) <|> (IntegerLiteral <$> integer)
    numberBoundary
    return literal
