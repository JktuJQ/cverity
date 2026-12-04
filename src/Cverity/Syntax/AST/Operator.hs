module Cverity.Syntax.AST.Operator
    ( BinaryOperator (..)
    ) where

data BinaryOperator
    = Add
    | Multiply
    deriving (Eq, Show)
