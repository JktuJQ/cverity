module Cverity.Syntax.AST.Expression where

import Cverity.Syntax.AST.Expression.Literal (Literal)
import Cverity.Syntax.AST.Expression.Operator (BinaryOperator, UnaryOperator)

data Expression
    = Literal Literal
    | UnaryExpression UnaryOperator Expression
    | BinaryExpression BinaryOperator Expression Expression
    deriving (Eq, Show)
