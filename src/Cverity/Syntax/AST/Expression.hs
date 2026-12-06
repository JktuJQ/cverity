module Cverity.Syntax.AST.Expression where

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.Expression.Literal (Literal)
import Cverity.Syntax.AST.Expression.Operator (BinaryOperator, UnaryOperator)

data Expression
    = Literal Literal
    | IdentifierExpression Identifier
    | UnaryExpression UnaryOperator Expression
    | BinaryExpression BinaryOperator Expression Expression
    deriving (Eq, Show)
