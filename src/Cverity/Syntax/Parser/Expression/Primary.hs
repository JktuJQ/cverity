{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression.Primary where

import Control.Applicative ((<|>))

import Text.Megaparsec (between)

import Cverity.Syntax.AST.Expression (Expression (IdentifierExpression, Literal))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (symbol)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Literal (literal)

primary :: Parser Expression -> Parser Expression
primary expression =
    Literal <$> literal
        <|> IdentifierExpression <$> identifier
        <|> between (symbol "(") (symbol ")") expression
