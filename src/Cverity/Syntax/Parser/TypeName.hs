module Cverity.Syntax.Parser.TypeName where

import Control.Applicative (optional)
import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.TypeName (TypeName (TypeName))
import Cverity.Syntax.AST.TypeName.Qualifiers (TypeQualifier)
import Cverity.Syntax.AST.TypeName.Specifiers (TypeSpecifier)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.TypeName.SpecifierQualifierList (specifierQualifierList)
import Cverity.Syntax.Parser.TypeName.TypeShapes (abstractTypeShape)

typeNameWith :: Parser shape -> Parser ([TypeQualifier], NonEmpty TypeSpecifier, shape)
typeNameWith shape = do
    (qualifiers, specifiers) <- specifierQualifierList
    parsedShape <- shape
    return (qualifiers, specifiers, parsedShape)

typeName :: Parser (TypeName Expression)
typeName = do
    (qualifiers, specifiers, shape) <- typeNameWith (optional abstractTypeShape)
    return (TypeName qualifiers specifiers shape)
