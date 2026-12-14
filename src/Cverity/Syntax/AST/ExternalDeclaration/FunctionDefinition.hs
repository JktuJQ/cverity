module Cverity.Syntax.AST.ExternalDeclaration.FunctionDefinition where

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.Statement (Statement)
import Cverity.Syntax.AST.Statement.Block (Block)
import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)

data FunctionDefinition
    = FunctionDefinition
        (SpecifierQualifierList Expression)
        (TypeShape (SpecifierQualifierList Expression) Expression Identifier)
        (Block Statement)
    deriving (Eq, Show)
