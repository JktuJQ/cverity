module Cverity.Syntax.AST.Declaration.Initializer where

import Cverity.Syntax.AST.Expression.Identifier (Identifier)

data Designator expression
    = ArrayDesignator expression
    | MemberDesignator Identifier
    deriving (Eq, Show)

newtype InitializerList expression
    = InitializerList [([Designator expression], Initializer expression)]
    deriving (Eq, Show)
data Initializer expression
    = ExpressionInitializer expression
    | BracedInitializer (InitializerList expression)
    deriving (Eq, Show)
