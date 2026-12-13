module Cverity.Syntax.Parser.TypeName.SpecifierQualifierList where

import Control.Applicative (many, (<|>))
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Text.Megaparsec (choice)

import Cverity.Syntax.AST.TypeName.Qualifiers (TypeQualifier, typeQualifierKeyword)
import Cverity.Syntax.AST.TypeName.Specifiers (TypeSpecifier, typeSpecifierKeyword, validTypeSpecifiers)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (keyword)

typeQualifier :: Parser TypeQualifier
typeQualifier = choice [qualifier <$ keyword (typeQualifierKeyword qualifier) | qualifier <- [minBound .. maxBound]]

typeSpecifier :: Parser TypeSpecifier
typeSpecifier = choice [specifier <$ keyword (typeSpecifierKeyword specifier) | specifier <- [minBound .. maxBound]]

specifierOrQualifier :: Parser (Either TypeQualifier TypeSpecifier)
specifierOrQualifier = Left <$> typeQualifier <|> Right <$> typeSpecifier

specifierQualifierList :: Parser ([TypeQualifier], NonEmpty TypeSpecifier)
specifierQualifierList = do
    firstWord <- specifierOrQualifier
    rest <- many specifierOrQualifier
    let (qualifiers, specifiers) = partitionEithers (firstWord : rest)
    case specifiers of
        [] -> fail "expected a type specifier"
        first : remaining
            | validTypeSpecifiers specifiers ->
                return (qualifiers, first :| remaining)
            | otherwise -> fail "invalid combination of type specifiers"
