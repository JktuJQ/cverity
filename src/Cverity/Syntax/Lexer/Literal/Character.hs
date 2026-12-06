{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Character where

import Control.Applicative (optional, some, (<|>))

import Text.Megaparsec (count', oneOf, satisfy, try)
import Text.Megaparsec.Char (char, hexDigitChar, octDigitChar, string)

import Cverity.Syntax.AST.Literal
    ( CharacterLiteral (CharacterConstant)
    , EncodingPrefix (..)
    , IntegerBase (Hexadecimal, Octal)
    , Literal (CharacterLiteral)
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

ordinaryCharacter :: Parser QuotedCharacter
ordinaryCharacter = SourceCharacter <$> satisfy (\c -> c /= '\'' && c /= '\\' && c /= '\n' && c /= '\r')

escapedCharacter :: Parser QuotedCharacter
escapedCharacter = do
    _ <- char '\\'
    (SimpleEscape <$> (controlEscape <|> symbolEscape)) <|> (NumericEscape <$> numericEscape)

characterConstant :: Parser CharacterLiteral
characterConstant = do
    prefix <- try (optional encodingPrefix <* char '\'')
    content <- ordinaryCharacter <|> escapedCharacter
    _ <- char '\''
    return (CharacterConstant prefix content)

characterLiteral :: Parser Literal
characterLiteral = lexeme (CharacterLiteral <$> characterConstant)
