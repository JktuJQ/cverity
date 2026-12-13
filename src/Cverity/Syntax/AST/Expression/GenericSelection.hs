module Cverity.Syntax.AST.Expression.GenericSelection where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.TypeName (TypeName)

data GenericAssociation expression
    = TypeAssociation (TypeName expression) expression
    deriving (Eq, Show)

data GenericAssociations expression
    = WithoutDefault (NonEmpty (GenericAssociation expression))
    | WithDefault [GenericAssociation expression] expression
    deriving (Eq, Show)

data GenericSelection expression
    = GenericSelection expression (GenericAssociations expression)
    deriving (Eq, Show)
