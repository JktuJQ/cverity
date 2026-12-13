module Cverity.Syntax.AST.Declaration where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Declaration.Declarator (InitDeclarator)
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName (TypeQualifier, TypeSpecifier)

data Declaration
    = Declaration [TypeQualifier] (NonEmpty TypeSpecifier) (NonEmpty (InitDeclarator Expression Identifier))
    deriving (Eq, Show)
