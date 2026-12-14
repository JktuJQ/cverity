{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.TypeName.TypeShapes where

import Control.Applicative (many, optional, (<|>))
import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (fromMaybe)

import Text.Megaparsec (try)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.TypeName.Qualifiers (PointerLayer (PointerLayer), TypeQualifier)
import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.AST.TypeName.TypeShapes
    ( ArrayBound (..)
    , ArrayShape (ArrayShape)
    , FunctionParameters (..)
    , FunctionShape (FunctionShape)
    , Parameter (..)
    , ParameterShape (NamedParameter, UnnamedParameter)
    , PointerShape (PointerShape)
    , TypeShape (..)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (KwStatic))
import Cverity.Syntax.Lexer (keyword)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator
    ( BracketPair (Parentheses, SquareBrackets)
    , bracketed
    , punctuatorSymbol
    )
import {-# SOURCE #-} Cverity.Syntax.Parser.Expression (expressionWithAssignment)
import {-# SOURCE #-} Cverity.Syntax.Parser.TypeName (specifierQualifierList)
import Cverity.Syntax.Parser.TypeName.SpecifierQualifierList (typeQualifier)

pointerLayer :: Parser PointerLayer
pointerLayer = PointerLayer <$> (punctuatorSymbol "*" *> many typeQualifier)

pointerShape
    :: Parser (TypeShape (SpecifierQualifierList Expression) Expression name)
    -> Parser (TypeShape (SpecifierQualifierList Expression) Expression name)
pointerShape base = do
    first <- pointerLayer
    rest <- many pointerLayer
    Pointer . PointerShape (first :| rest) <$> base

arrayBound :: Bool -> Parser (ArrayBound Expression)
arrayBound allowStar = do
    let sizedBound = ExpressionBound <$> expressionWithAssignment
    let explicitBound =
            if allowStar
                then try sizedBound <|> (UnspecifiedVariableBound <$ punctuatorSymbol "*")
                else sizedBound
    fromMaybe OmittedBound <$> optional explicitBound

arrayContents :: Bool -> Parser ([TypeQualifier], ArrayBound Expression)
arrayContents allowQualifiedStar = do
    leadingStatic <- optional (keyword KwStatic)
    qualifiers <- many typeQualifier
    static <- case leadingStatic of
        Just _ -> return leadingStatic
        Nothing -> optional (keyword KwStatic)
    bound <- case static of
        Just _ -> StaticBound <$> expressionWithAssignment
        Nothing -> arrayBound (allowQualifiedStar || null qualifiers)
    return (qualifiers, bound)

arraySuffix
    :: Bool
    -> Parser
        ( TypeShape (SpecifierQualifierList Expression) Expression name
          -> TypeShape (SpecifierQualifierList Expression) Expression name
        )
arraySuffix allowQualifiedStar = do
    (qualifiers, bound) <-
        bracketed SquareBrackets (arrayContents allowQualifiedStar)
    return (\base -> Array (ArrayShape base qualifiers bound))

parameter :: Parser (Parameter (SpecifierQualifierList Expression) Expression)
parameter = do
    specifiers <- specifierQualifierList
    shape <-
        try (NamedParameter <$> typeShapeWith identifier)
            <|> UnnamedParameter <$> optional abstractTypeShape
    return (Parameter specifiers shape)

remainingParameters
    :: [Parameter (SpecifierQualifierList Expression) Expression]
    -> Parser (FunctionParameters (SpecifierQualifierList Expression) Expression)
remainingParameters reversed = do
    comma <- optional (punctuatorSymbol ",")
    case comma of
        Nothing -> return (FixedParameters (reverse reversed))
        Just _ ->
            (VariadicParameters (reverse reversed) <$ punctuatorSymbol "...")
                <|> (parameter >>= \next -> remainingParameters (next : reversed))

functionParameters :: Parser (FunctionParameters (SpecifierQualifierList Expression) Expression)
functionParameters =
    (VariadicParameters [] <$ punctuatorSymbol "...")
        <|> (parameter >>= \first -> remainingParameters [first])
        <|> return (FixedParameters [])

functionSuffix
    :: Parser
        ( TypeShape (SpecifierQualifierList Expression) Expression name
          -> TypeShape (SpecifierQualifierList Expression) Expression name
        )
functionSuffix = do
    parameters <- bracketed Parentheses functionParameters
    return (\base -> Function (FunctionShape base parameters))

typeShapeWith :: Parser name -> Parser (TypeShape (SpecifierQualifierList Expression) Expression name)
typeShapeWith name =
    let direct = do
            base <- (TypeNameSlot <$> name) <|> bracketed Parentheses (typeShapeWith name)
            suffixes <- many (arraySuffix True <|> functionSuffix)
            return (foldl' (flip ($)) base suffixes)
     in pointerShape direct <|> direct

abstractTypeShape :: Parser (TypeShape (SpecifierQualifierList Expression) Expression ())
abstractTypeShape =
    let direct = do
            nested <- optional (try (bracketed Parentheses abstractTypeShape))
            suffixes <- many (arraySuffix False <|> functionSuffix)
            let base = fromMaybe (TypeNameSlot ()) nested
            guard (not (null suffixes && null nested))
            return (foldl' (flip ($)) base suffixes)
     in pointerShape (fromMaybe (TypeNameSlot ()) <$> optional direct) <|> direct
