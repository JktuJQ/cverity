{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration where

import Control.Applicative (many)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (symbol, terminated)
import Cverity.Syntax.Parser.Declaration.Declarators (initDeclarator)
import Cverity.Syntax.Parser.TypeName.SpecifierQualifierList (specifierQualifierList)

declaration :: Parser Declaration
declaration = terminated $ do
    (qualifiers, specifiers) <- specifierQualifierList
    first <- initDeclarator
    rest <- many (symbol "," *> initDeclarator)
    return (Declaration qualifiers specifiers (first :| rest))
