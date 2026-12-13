{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration.Declarators where

import Control.Applicative (many, optional, (<|>))
import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (fromMaybe)

import Text.Megaparsec (between, try)

import Cverity.Syntax.AST.Declaration.Declarator
    ( ArrayBound (..)
    , ArrayDeclarator (ArrayDeclarator)
    , Declarator (..)
    , FunctionDeclarator (FunctionDeclarator)
    , FunctionParameters (..)
    , InitDeclarator (..)
    , Parameter (..)
    , ParameterDeclarator (NamedParameter, UnnamedParameter)
    , PointerDeclarator (PointerDeclarator)
    )
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName (TypeQualifier)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (KwStatic))
import Cverity.Syntax.Lexer (keyword, symbol)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol)
import Cverity.Syntax.Parser.Expression.Operator (expressionWithAssignment)
import Cverity.Syntax.Parser.TypeName (pointerLayer, typeQualifier, typeSpecifiers)

namedDeclarator :: Parser (Declarator Expression Identifier)
namedDeclarator = DeclaratorName <$> identifier

pointerDeclarator :: Parser (Declarator Expression name) -> Parser (Declarator Expression name)
pointerDeclarator base = do
    first <- pointerLayer
    rest <- many pointerLayer
    Pointer . PointerDeclarator (first :| rest) <$> base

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

arraySuffix :: Bool -> Parser (Declarator Expression name -> Declarator Expression name)
arraySuffix allowQualifiedStar = do
    (qualifiers, bound) <-
        between (punctuatorSymbol "[") (punctuatorSymbol "]") (arrayContents allowQualifiedStar)
    return (\base -> Array (ArrayDeclarator base qualifiers bound))

parameter :: Parser (Parameter Expression)
parameter = do
    (qualifiers, specifiers) <- typeSpecifiers
    parameterDeclarator <-
        try (NamedParameter <$> declarator) <|> UnnamedParameter <$> optional abstractDeclarator
    return (Parameter qualifiers specifiers parameterDeclarator)

remainingParameters :: [Parameter Expression] -> Parser (FunctionParameters Expression)
remainingParameters reversed = do
    comma <- optional (symbol ",")
    case comma of
        Nothing -> return (FixedParameters (reverse reversed))
        Just _ ->
            (VariadicParameters (reverse reversed) <$ punctuatorSymbol "...")
                <|> (parameter >>= \next -> remainingParameters (next : reversed))

functionParameters :: Parser (FunctionParameters Expression)
functionParameters =
    (VariadicParameters [] <$ punctuatorSymbol "...")
        <|> (parameter >>= \first -> remainingParameters [first])
        <|> return (FixedParameters [])

functionSuffix :: Parser (Declarator Expression name -> Declarator Expression name)
functionSuffix = do
    parameters <- between (symbol "(") (symbol ")") functionParameters
    return (\base -> Function (FunctionDeclarator base parameters))

directDeclarator :: Parser (Declarator Expression Identifier)
directDeclarator = do
    base <- namedDeclarator <|> between (symbol "(") (symbol ")") declarator
    suffixes <- many (arraySuffix True <|> functionSuffix)
    return (foldl' (flip ($)) base suffixes)

declarator :: Parser (Declarator Expression Identifier)
declarator = pointerDeclarator directDeclarator <|> directDeclarator

directAbstractDeclarator :: Parser (Declarator Expression ())
directAbstractDeclarator = do
    nested <- optional (try (between (symbol "(") (symbol ")") abstractDeclarator))
    suffixes <- many (arraySuffix False <|> functionSuffix)
    let base = fromMaybe (DeclaratorName ()) nested
    guard (not (null suffixes && null nested))
    return (foldl' (flip ($)) base suffixes)

abstractDeclarator :: Parser (Declarator Expression ())
abstractDeclarator =
    pointerDeclarator (fromMaybe (DeclaratorName ()) <$> optional directAbstractDeclarator)
        <|> directAbstractDeclarator

initDeclarator :: Parser (InitDeclarator Expression Identifier)
initDeclarator = InitDeclarator <$> declarator <*> optional (punctuatorSymbol "=" *> expressionWithAssignment)
