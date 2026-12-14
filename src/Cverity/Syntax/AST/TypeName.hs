module Cverity.Syntax.AST.TypeName where

import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)

data TypeName expression
    = TypeName
        (SpecifierQualifierList expression)
        (Maybe (TypeShape (SpecifierQualifierList expression) expression ()))
    deriving (Eq, Show)
