module Cverity.Syntax.Parser.TypeName.SpecifierQualifierList where

import Control.Applicative (many, (<|>))
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Text.Megaparsec (choice)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.TypeName.Qualifiers (TypeQualifier, typeQualifierKeyword)
import Cverity.Syntax.AST.TypeName.Specifiers
    ( SpecifierQualifierList (SpecifierQualifierList)
    , TypeSpecifier
    , validTypeSpecifiers
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (keyword)

typeQualifier :: Parser TypeQualifier
typeQualifier = choice [qualifier <$ keyword (typeQualifierKeyword qualifier) | qualifier <- [minBound .. maxBound]]

specifierQualifierListWith :: Parser (TypeSpecifier Expression) -> Parser (SpecifierQualifierList Expression)
specifierQualifierListWith typeSpecifier = do
    let specifierOrQualifier = Left <$> typeQualifier <|> Right <$> typeSpecifier
    firstWord <- specifierOrQualifier
    rest <- many specifierOrQualifier
    let (qualifiers, specifiers) = partitionEithers (firstWord : rest)
    case specifiers of
        [] -> fail "expected a type specifier"
        first : remaining
            | validTypeSpecifiers specifiers ->
                return (SpecifierQualifierList qualifiers (first :| remaining))
            | otherwise -> fail "invalid combination of type specifiers"
