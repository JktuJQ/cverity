{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.TypeName where

import Control.Applicative (many, (<|>))
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Text.Megaparsec (choice, try)

import Cverity.Syntax.AST.TypeName
    ( PointerLayer (PointerLayer)
    , TypeName (TypeName)
    , TypeQualifier
    , TypeSpecifier
    , typeQualifierKeyword
    , typeSpecifierKeyword
    , validTypeSpecifiers
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (keyword, symbol)

typeSpecifier :: Parser TypeSpecifier
typeSpecifier = choice [specifier <$ keyword (typeSpecifierKeyword specifier) | specifier <- [minBound .. maxBound]]

typeQualifier :: Parser TypeQualifier
typeQualifier = choice [qualifier <$ keyword (typeQualifierKeyword qualifier) | qualifier <- [minBound .. maxBound]]

typeWord :: Parser (Either TypeQualifier TypeSpecifier)
typeWord = Left <$> typeQualifier <|> Right <$> typeSpecifier

pointerLayer :: Parser PointerLayer
pointerLayer = PointerLayer <$> (symbol "*" *> many typeQualifier)

typeNameStartingWith :: Parser (Either TypeQualifier TypeSpecifier) -> Parser TypeName
typeNameStartingWith start = do
    firstWord <- start
    rest <- many typeWord
    let (qualifiers, specifiers) = partitionEithers (firstWord : rest)
    case specifiers of
        [] -> fail "expected a type specifier"
        first : remaining
            | validTypeSpecifiers specifiers ->
                TypeName qualifiers (first :| remaining) <$> many pointerLayer
            | otherwise -> fail "invalid combination of type specifiers"

typeName :: Parser TypeName
typeName = typeNameStartingWith typeWord

parenthesizedTypeName :: Parser TypeName
parenthesizedTypeName = typeNameStartingWith (try (symbol "(" *> typeWord)) <* symbol ")"
