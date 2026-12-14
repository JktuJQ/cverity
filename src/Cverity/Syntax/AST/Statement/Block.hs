module Cverity.Syntax.AST.Statement.Block where

import Cverity.Syntax.AST.Declaration (Declaration)
import Cverity.Syntax.AST.Statement.Label (Label)

data BlockItem statement
    = BlockDeclaration Declaration
    | BlockStatement statement
    | BlockLabel Label
    deriving (Eq, Show)

newtype Block statement
    = Block [BlockItem statement]
    deriving (Eq, Show)
