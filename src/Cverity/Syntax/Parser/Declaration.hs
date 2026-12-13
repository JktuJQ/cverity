{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration where

import Control.Monad.Combinators.NonEmpty (sepBy1)

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol, terminated)
import Cverity.Syntax.Parser.Declaration.Declarators (initDeclarator)
import Cverity.Syntax.Parser.TypeName.SpecifierQualifierList (specifierQualifierList)

declaration :: Parser Declaration
declaration = terminated $ do
    (qualifiers, specifiers) <- specifierQualifierList
    declarators <- initDeclarator `sepBy1` punctuatorSymbol ","
    return (Declaration qualifiers specifiers declarators)
