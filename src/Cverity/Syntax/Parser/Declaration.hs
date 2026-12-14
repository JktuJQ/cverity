{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration where

import Control.Applicative (optional)
import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Control.Monad.Combinators.NonEmpty (sepBy1)

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.AST.TypeName.Specifiers
    ( SpecifierQualifierList (SpecifierQualifierList)
    , StructOrUnionSpecifier (StructOrUnionDefinition)
    , TypeSpecifier (EnumSpecifier, StructSpecifier, UnionSpecifier)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol, terminated)
import Cverity.Syntax.Parser.Declaration.Declarators (initDeclarator)
import Cverity.Syntax.Parser.TypeName (specifierQualifierList)

declaration :: Parser Declaration
declaration = terminated $ do
    specifiers <- specifierQualifierList
    declarators <- optional (initDeclarator `sepBy1` punctuatorSymbol ",")
    case (specifiers, declarators) of
        (_, Just _) -> return ()
        (SpecifierQualifierList _ (specifier :| []), Nothing) -> do
            let allowsOmission = case specifier of
                    StructSpecifier (StructOrUnionDefinition Nothing _) -> False
                    UnionSpecifier (StructOrUnionDefinition Nothing _) -> False
                    StructSpecifier _ -> True
                    UnionSpecifier _ -> True
                    EnumSpecifier _ -> True
                    _ -> False
            unless allowsOmission (fail "expected a declarator")
        _ -> fail "expected a declarator"
    return (Declaration specifiers declarators)
