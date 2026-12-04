module Cverity.Syntax.AST.Literal
    ( Literal (..)
    ) where

newtype Literal = IntegerLiteral Integer
    deriving (Eq, Show)
