module Cverity.Syntax.AST.Declaration where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Declaration.Initializer (Initializer)
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Qualifiers (TypeQualifier)
import Cverity.Syntax.AST.TypeName.Specifiers (TypeSpecifier)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)

data Declaration
    = Declaration
        [TypeQualifier]
        (NonEmpty TypeSpecifier)
        (NonEmpty (TypeShape Expression Identifier, Maybe (Initializer Expression)))
    deriving (Eq, Show)
