{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Bool where

import Control.Applicative ((<|>))

import Cverity.Syntax.AST.Expression.Literal (Literal (BooleanLiteral))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (keyword)

booleanLiteral :: Parser Literal
booleanLiteral =
    BooleanLiteral True <$ keyword "true"
        <|> BooleanLiteral False <$ keyword "false"
