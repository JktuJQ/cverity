module Cverity.Syntax.AST.Expression.MemberAccess where

data MemberAccess
    = DirectMember
    | PointerMember
    deriving (Eq, Show)
