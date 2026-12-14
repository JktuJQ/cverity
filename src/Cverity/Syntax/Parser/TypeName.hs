module Cverity.Syntax.Parser.TypeName where

import Control.Applicative (optional)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.TypeName (TypeName (TypeName))
import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.TypeName.SpecifierQualifierList (specifierQualifierListWith)
import Cverity.Syntax.Parser.TypeName.TypeShapes (abstractTypeShape)
import Cverity.Syntax.Parser.TypeName.TypeSpecifier (typeSpecifier)

specifierQualifierList :: Parser (SpecifierQualifierList Expression)
specifierQualifierList = specifierQualifierListWith typeSpecifier

typeNameWith :: Parser shape -> Parser (SpecifierQualifierList Expression, shape)
typeNameWith shape = (,) <$> specifierQualifierList <*> shape

typeName :: Parser (TypeName Expression)
typeName = do
    (specifiers, shape) <- typeNameWith (optional abstractTypeShape)
    return (TypeName specifiers shape)
