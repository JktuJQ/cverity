module Cverity.Syntax.AST.Declaration where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName (TypeQualifier, TypeShape, TypeSpecifier)

data Declaration
    = Declaration
        [TypeQualifier]
        (NonEmpty TypeSpecifier)
        (NonEmpty (TypeShape Expression Identifier, Maybe Expression))
    deriving (Eq, Show)
