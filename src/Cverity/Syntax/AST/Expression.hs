module Cverity.Syntax.AST.Expression
    ( Expr (..)
    ) where

import Cverity.Syntax.AST.Literal (Literal)
import Cverity.Syntax.AST.Operator (BinaryOperator)

data Expr
    = Literal Literal
    | ApplyBinary BinaryOperator Expr Expr
    deriving (Eq, Show)
