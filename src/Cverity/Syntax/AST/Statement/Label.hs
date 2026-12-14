module Cverity.Syntax.AST.Statement.Label where

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)

newtype LabelName
    = LabelName Identifier
    deriving (Eq, Show)

data SwitchLabel
    = CaseLabel Expression
    | DefaultLabel
    deriving (Eq, Show)

data Label
    = NamedLabel LabelName
    | SwitchLabel SwitchLabel
    deriving (Eq, Show)
