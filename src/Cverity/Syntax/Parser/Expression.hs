module Cverity.Syntax.Parser.Expression where

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.Expression.Operator (fullExpression)

expression :: Parser Expression
expression = fullExpression
