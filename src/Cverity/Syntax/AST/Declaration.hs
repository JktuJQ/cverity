module Cverity.Syntax.AST.Declaration where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Declaration.Initializer (Initializer)
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)

data Declaration
    = Declaration
        (SpecifierQualifierList Expression)
        ( Maybe
            (NonEmpty (TypeShape (SpecifierQualifierList Expression) Expression Identifier, Maybe (Initializer Expression)))
        )
    deriving (Eq, Show)
