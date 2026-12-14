module Cverity.Syntax.Parser.Expression.Primary where

import Control.Applicative ((<|>))

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Punctuator (BracketPair (Parentheses), bracketed)
import Cverity.Syntax.Parser.Expression.GenericSelection (genericSelection)
import Cverity.Syntax.Parser.Expression.Identifier (identifierExpression)
import Cverity.Syntax.Parser.Expression.Literal (literalExpression)

primary :: Parser Expression -> Parser Expression
primary expression =
    literalExpression
        <|> genericSelection
        <|> identifierExpression
        <|> bracketed Parentheses expression
