module Cverity.Syntax.AST.Expression where

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.Expression.Literal (Literal)
import Cverity.Syntax.AST.Expression.Operator (Operator)

data Expression
    = Literal Literal
    | IdentifierExpression Identifier
    | OperatorExpression (Operator Expression)
    deriving (Eq, Show)
