module Cverity.Syntax.AST.ExternalDeclaration where

import Cverity.Syntax.AST.Declaration (Declaration)
import Cverity.Syntax.AST.ExternalDeclaration.FunctionDefinition (FunctionDefinition)

data ExternalDeclaration
    = DeclarationItem Declaration
    | FunctionDefinitionItem FunctionDefinition
    deriving (Eq, Show)
