module Cverity.Syntax.AST.Declaration.Initializer where

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)

data Designator
    = ArrayDesignator Expression
    | MemberDesignator Identifier
    deriving (Eq, Show)

data Initializer
    = ExpressionInitializer Expression
    | BracedInitializer [([Designator], Initializer)]
    deriving (Eq, Show)
