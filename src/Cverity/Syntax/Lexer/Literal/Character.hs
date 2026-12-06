{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Character where

import Control.Applicative (optional, some, (<|>))

import Text.Megaparsec (count, count', oneOf, satisfy, try)
import Text.Megaparsec.Char (char, hexDigitChar, octDigitChar, string)

import Cverity.Syntax.AST.Expression (Literal (CharacterLiteral))
import Cverity.Syntax.AST.Expression.Literal
    ( CharacterLiteral (CharacterConstant)
    , EncodingPrefix (..)
    , IntegerBase (Hexadecimal, Octal)
    , QuotedCharacter (..)
    , integerDigitValue
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)

encodingPrefix :: Parser EncodingPrefix
encodingPrefix =
    Utf8 <$ string "u8"
        <|> Utf16 <$ char 'u'
        <|> Utf32 <$ char 'U'
        <|> Wide <$ char 'L'

controlEscape :: Parser Char
controlEscape = oneOf ['a', 'b', 'f', 'n', 'r', 't', 'v']

symbolEscape :: Parser Char
symbolEscape = oneOf ['\'', '"', '?', '\\']

numericEscape :: Parser Integer
numericEscape =
    integerDigitValue Hexadecimal <$> (char 'x' *> some hexDigitChar)
        <|> integerDigitValue Octal <$> count' 1 3 octDigitChar

universalCharacterName :: Parser Integer
universalCharacterName = do
    width <- 4 <$ char 'u' <|> 8 <$ char 'U'
    digits <- count width hexDigitChar
    return (integerDigitValue Hexadecimal digits)

escapedCharacter :: Parser QuotedCharacter
escapedCharacter = do
    _ <- char '\\'
    SimpleEscape <$> (controlEscape <|> symbolEscape)
        <|> NumericEscape <$> numericEscape
        <|> UniversalCharacterName <$> universalCharacterName

ordinaryCharacter :: Parser QuotedCharacter
ordinaryCharacter = SourceCharacter <$> satisfy (\c -> c /= '\'' && c /= '\\' && c /= '\n' && c /= '\r')

characterConstant :: Parser CharacterLiteral
characterConstant = do
    prefix <- try (optional encodingPrefix <* char '\'')
    let element = ordinaryCharacter <|> escapedCharacter
    content <- case prefix of
        Nothing -> some element
        Just Wide -> some element
        _ -> count 1 element
    _ <- char '\''
    return (CharacterConstant prefix content)

characterLiteral :: Parser Literal
characterLiteral = lexeme (CharacterLiteral <$> characterConstant)
