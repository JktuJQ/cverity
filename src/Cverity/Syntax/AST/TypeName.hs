module Cverity.Syntax.AST.TypeName where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.Keyword (Keyword (..))

data TypeName expression
    = TypeName [TypeQualifier] (NonEmpty TypeSpecifier) (Maybe (TypeShape expression ()))
    deriving (Eq, Show)
