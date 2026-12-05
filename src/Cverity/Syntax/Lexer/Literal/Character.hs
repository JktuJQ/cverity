module Cverity.Syntax.Lexer.Literal.Character
    ( character
    ) where

import Control.Applicative (some, (<|>))

import Text.Megaparsec (between, count', oneOf, satisfy)
import Text.Megaparsec.Char (char, hexDigitChar, octDigitChar)

import Cverity.Syntax.AST.Literal
    ( IntegerBase (Hexadecimal, Octal)
    , Literal (CharacterLiteral)
    , QuotedCharacter (..)
    , integerDigitValue
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)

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

character :: Parser Literal
character = lexeme $ do
    content <- between (char '\'') (char '\'') $ ordinaryCharacter <|> escapedCharacter
    return (CharacterLiteral content)
