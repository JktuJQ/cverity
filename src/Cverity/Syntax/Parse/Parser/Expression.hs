{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parse.Parser.Expression
    ( expression
    ) where

import Control.Applicative ((<|>))

import Control.Monad.Combinators.Expr (Operator (InfixL), makeExprParser)
import Text.Megaparsec (between)

import Cverity.Syntax.AST (BinaryOperator (..), Expr (..), Literal (..))
import Cverity.Syntax.Parse.Common (Parser)
import Cverity.Syntax.Parse.Lexer (integer, symbol)

expression :: Parser Expr
expression =
    makeExprParser
        atom
        [ [InfixL (ApplyBinary Multiply <$ symbol "*")]
        , [InfixL (ApplyBinary Add <$ symbol "+")]
        ]

atom :: Parser Expr
atom =
    Literal . IntegerLiteral
        <$> integer
        <|> between (symbol "(") (symbol ")") expression
