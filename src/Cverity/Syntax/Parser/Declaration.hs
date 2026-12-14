{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration where

import Control.Applicative (many, optional)
import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Specifiers
    ( SpecifierQualifierList (SpecifierQualifierList)
    , StructOrUnionSpecifier (StructOrUnionDefinition)
    , TypeSpecifier (EnumSpecifier, StructSpecifier, UnionSpecifier)
    )
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol, terminated)
import Cverity.Syntax.Parser.Declaration.Declarators (declarator, initDeclaratorWith)
import Cverity.Syntax.Parser.TypeName (specifierQualifierList)

declarationWith
    :: SpecifierQualifierList Expression
    -> Maybe (TypeShape (SpecifierQualifierList Expression) Expression Identifier)
    -> Parser Declaration
declarationWith specifiers first = terminated $ do
    declarators <-
        traverse
            ( \shape -> (:|) <$> initDeclaratorWith shape <*> many (punctuatorSymbol "," *> (declarator >>= initDeclaratorWith))
            )
            first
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

declaration :: Parser Declaration
declaration = do
    specifiers <- specifierQualifierList
    first <- optional declarator
    declarationWith specifiers first
