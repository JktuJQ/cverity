{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression where

import Control.Applicative ((<|>))

import Control.Monad.Combinators.Expr (Operator (InfixL), makeExprParser)
import Text.Megaparsec (between)

import Cverity.Syntax.AST.Expression (Expr (..))
import Cverity.Syntax.AST.Operator (BinaryOperator (..))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (symbol)
import Cverity.Syntax.Lexer.Literal (literal)

expression :: Parser Expr
expression =
    makeExprParser
        atom
        [ [InfixL (ApplyBinary Multiply <$ symbol "*")]
        , [InfixL (ApplyBinary Add <$ symbol "+")]
        ]

atom :: Parser Expr
atom =
    Literal <$> literal
        <|> between (symbol "(") (symbol ")") expression
