module Cverity.Syntax.AST.TypeName where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.TypeName.Qualifiers (TypeQualifier)
import Cverity.Syntax.AST.TypeName.Specifiers (TypeSpecifier)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)

data TypeName expression
    = TypeName [TypeQualifier] (NonEmpty TypeSpecifier) (Maybe (TypeShape expression ()))
    deriving (Eq, Show)
