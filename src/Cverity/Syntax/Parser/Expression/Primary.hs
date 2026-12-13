{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression.Primary where

import Control.Applicative ((<|>))

import Text.Megaparsec (between)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol)
import Cverity.Syntax.Parser.Expression.GenericSelection (genericSelection)
import Cverity.Syntax.Parser.Expression.Identifier (identifierExpression)
import Cverity.Syntax.Parser.Expression.Literal (literalExpression)

primary :: Parser Expression -> Parser Expression
primary expression =
    identifierExpression
        <|> literalExpression
        <|> genericSelection
        <|> between (punctuatorSymbol "(") (punctuatorSymbol ")") expression
