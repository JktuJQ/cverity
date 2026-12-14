module Cverity.Syntax.AST.TranslationUnit where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.ExternalDeclaration (ExternalDeclaration)

newtype TranslationUnit
    = TranslationUnit (NonEmpty ExternalDeclaration)
    deriving (Eq, Show)
