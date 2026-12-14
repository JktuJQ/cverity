{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.TypeName.TypeSpecifier where

import Control.Applicative (many, optional, (<|>))
import Data.List.NonEmpty (NonEmpty ((:|)))

import Control.Monad.Combinators.NonEmpty (sepBy1, sepEndBy1)
import Text.Megaparsec (choice, try)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.TypeName.Specifiers
    ( EnumSpecifier (..)
    , Enumerator (Enumerator)
    , Field (..)
    , FieldGroup (FieldGroup)
    , SpecifierQualifierList (SpecifierQualifierList)
    , StructOrUnionSpecifier (..)
    , TypeSpecifier (..)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (..))
import Cverity.Syntax.Lexer (keyword)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator
    ( BracketPair (Braces, Parentheses)
    , bracketed
    , punctuatorSymbol
    , terminated
    )
import {-# SOURCE #-} Cverity.Syntax.Parser.Expression (expressionWithConditional)
import {-# SOURCE #-} Cverity.Syntax.Parser.TypeName (specifierQualifierList)
import Cverity.Syntax.Parser.TypeName.TypeShapes (typeShapeWith)

builtinTypeSpecifier :: Parser (TypeSpecifier Expression)
builtinTypeSpecifier =
    choice
        [ specifier <$ keyword word
        | (word, specifier) <-
            [ (KwVoid, VoidSpecifier)
            , (KwBool, BoolSpecifier)
            , (KwChar, CharSpecifier)
            , (KwShort, ShortSpecifier)
            , (KwInt, IntSpecifier)
            , (KwLong, LongSpecifier)
            , (KwSigned, SignedSpecifier)
            , (KwUnsigned, UnsignedSpecifier)
            , (KwFloat, FloatSpecifier)
            , (KwDouble, DoubleSpecifier)
            , (KwComplex, ComplexSpecifier)
            , (KwDecimal32, Decimal32Specifier)
            , (KwDecimal64, Decimal64Specifier)
            , (KwDecimal128, Decimal128Specifier)
            ]
        ]
        <|> BitIntSpecifier <$> (keyword KwBitInt *> bracketed Parentheses expressionWithConditional)

field :: Parser (Field Expression)
field = do
    let bitWidth = punctuatorSymbol ":" *> expressionWithConditional
    (BitField Nothing <$> bitWidth) <|> do
        shape <- typeShapeWith identifier
        width <- optional bitWidth
        return (maybe (NamedField shape) (BitField (Just shape)) width)

fieldGroup :: Parser (FieldGroup Expression)
fieldGroup = terminated $ do
    specifiers <- specifierQualifierList
    fields <- optional (field `sepBy1` punctuatorSymbol ",")
    case (specifiers, fields) of
        (_, Just _) -> return (FieldGroup specifiers fields)
        (SpecifierQualifierList _ (StructSpecifier (StructOrUnionDefinition Nothing _) :| []), Nothing) ->
            return (FieldGroup specifiers Nothing)
        (SpecifierQualifierList _ (UnionSpecifier (StructOrUnionDefinition Nothing _) :| []), Nothing) ->
            return (FieldGroup specifiers Nothing)
        _ -> fail "expected a field"

structOrUnionSpecifier :: Parser (TypeSpecifier Expression)
structOrUnionSpecifier = do
    constructor <- StructSpecifier <$ keyword KwStruct <|> UnionSpecifier <$ keyword KwUnion
    tag <- optional identifier
    fields <- optional (bracketed Braces ((:|) <$> fieldGroup <*> many fieldGroup))
    case (tag, fields) of
        (_, Just body) -> return (constructor (StructOrUnionDefinition tag body))
        (Just name, Nothing) -> return (constructor (StructOrUnionReference name))
        (Nothing, Nothing) -> fail "expected a tag or field groups"

enumerator :: Parser (Enumerator Expression)
enumerator = Enumerator <$> identifier <*> optional (punctuatorSymbol "=" *> expressionWithConditional)

enumSpecifier :: Parser (TypeSpecifier Expression)
enumSpecifier = do
    _ <- keyword KwEnum
    tag <- optional identifier
    underlying <- optional (try (punctuatorSymbol ":" *> specifierQualifierList))
    entries <- optional (bracketed Braces (enumerator `sepEndBy1` punctuatorSymbol ","))
    EnumSpecifier <$> case (tag, underlying, entries) of
        (_, _, Just values) -> return (EnumDefinition tag underlying values)
        (Just name, Just base, Nothing) -> return (EnumForwardDeclaration name base)
        (Just name, Nothing, Nothing) -> return (EnumReference name)
        (Nothing, _, Nothing) -> fail "expected an enum tag or enumerators"

typeSpecifier :: Parser (TypeSpecifier Expression)
typeSpecifier = builtinTypeSpecifier <|> structOrUnionSpecifier <|> enumSpecifier
