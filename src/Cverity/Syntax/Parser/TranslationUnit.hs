module Cverity.Syntax.Parser.TranslationUnit where

import Control.Monad.Combinators.NonEmpty (some)

import Cverity.Syntax.AST.TranslationUnit (TranslationUnit (TranslationUnit))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.ExternalDeclaration (externalDeclaration)

translationUnit :: Parser TranslationUnit
translationUnit = TranslationUnit <$> some externalDeclaration
