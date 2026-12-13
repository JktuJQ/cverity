module Cverity.Syntax.Parser.Expression where

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Common (Parser)

unaryExpression :: Parser Expression
expressionWithCast :: Parser Expression
expressionWithConditional :: Parser Expression
expressionWithAssignment :: Parser Expression
expression :: Parser Expression
