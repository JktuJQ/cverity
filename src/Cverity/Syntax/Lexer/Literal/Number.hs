{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Number
    ( integer
    ) where

import Control.Applicative (many, optional, (<|>))
import Control.Applicative.Permutations (runPermutation, toPermutationWithDefault)
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit)

import Text.Megaparsec
    ( notFollowedBy
    , oneOf
    , satisfy
    )
import Text.Megaparsec.Char (binDigitChar, char, digitChar, hexDigitChar, octDigitChar, string)

import Cverity.Syntax.AST.Literal
    ( IntegerBase (..)
    , IntegerLength (..)
    , IntegerSuffix (..)
    , Literal (..)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)

digitsWithSeparators :: Integer -> Parser Char -> Parser Char -> Parser Integer
digitsWithSeparators base firstDigit digit = do
    first <- firstDigit
    rest <- many $ do
        _ <- optional (char '\'')
        digit
    pure $
        foldl'
            (\value next -> value * base + toInteger (digitToInt next))
            (toInteger (digitToInt first))
            rest

binary :: Parser (IntegerBase, Integer)
binary = do
    _ <- string "0b" <|> string "0B"
    value <- digitsWithSeparators 2 binDigitChar binDigitChar
    pure (Binary, value)

octal :: Parser (IntegerBase, Integer)
octal = do
    value <- digitsWithSeparators 8 (char '0') octDigitChar
    pure (Octal, value)

decimal :: Parser (IntegerBase, Integer)
decimal = do
    value <- digitsWithSeparators 10 (notFollowedBy (char '0') *> digitChar) digitChar
    pure (Decimal, value)

hexadecimal :: Parser (IntegerBase, Integer)
hexadecimal = do
    _ <- string "0x" <|> string "0X"
    value <- digitsWithSeparators 16 hexDigitChar hexDigitChar
    pure (Hexadecimal, value)

longSuffix :: Parser IntegerLength
longSuffix = do
    first <- oneOf ("lL" :: String)
    second <- optional (char first)
    pure $ case second of
        Just _ -> LongLong
        Nothing -> Long

unsignedSuffix :: Parser Bool
unsignedSuffix = True <$ oneOf ("uU" :: String)

integer :: Parser Literal
integer = lexeme $ do
    (base, value) <- binary <|> hexadecimal <|> octal <|> decimal
    suffix <-
        runPermutation $
            IntegerSuffix
                <$> toPermutationWithDefault False unsignedSuffix
                <*> toPermutationWithDefault DefaultLength longSuffix
    notFollowedBy $
        satisfy $
            \c -> isDigit c || isAsciiLower c || isAsciiUpper c || c == '_' || c == '.' || c == '\''
    pure (IntegerLiteral base value suffix)
