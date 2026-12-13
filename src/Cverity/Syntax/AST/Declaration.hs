module Cverity.Syntax.AST.Declaration where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Expression (Expression, Identifier)
import Cverity.Syntax.AST.TypeName (PointerLayer, TypeQualifier, TypeSpecifier)

data Declarator = Declarator [PointerLayer] Identifier
    deriving (Eq, Show)

data InitDeclarator = InitDeclarator Declarator (Maybe Expression)
    deriving (Eq, Show)

data Declaration = Declaration [TypeQualifier] (NonEmpty TypeSpecifier) (NonEmpty InitDeclarator)
    deriving (Eq, Show)
