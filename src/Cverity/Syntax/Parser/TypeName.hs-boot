module Cverity.Syntax.Parser.TypeName where

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.Common (Parser)

specifierQualifierList :: Parser (SpecifierQualifierList Expression)
