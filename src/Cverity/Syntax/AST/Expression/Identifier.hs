module Cverity.Syntax.AST.Expression.Identifier where

import Data.Text (Text)

newtype Identifier
    = Identifier Text
    deriving (Eq, Show)
