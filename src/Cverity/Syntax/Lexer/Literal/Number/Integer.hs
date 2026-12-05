{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Number.Integer
    ( integer
    ) where

import Control.Applicative (optional, (<|>))
import Control.Applicative.Permutations (runPermutation, toPermutationWithDefault)
import Text.Megaparsec (notFollowedBy, oneOf)
import Text.Megaparsec.Char (binDigitChar, char, digitChar, hexDigitChar, octDigitChar, string)

import Cverity.Syntax.AST.Literal
    ( IntegerBase (..)
    , IntegerLength (..)
    , IntegerLiteral (..)
    , IntegerSuffix (..)
    , integerRadix
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Number.Digits (digitSequence, digitValue)

binary :: Parser (IntegerBase, [Char])
binary = do
    _ <- string "0b" <|> string "0B"
    digits <- digitSequence binDigitChar binDigitChar
    return (Binary, digits)

octal :: Parser (IntegerBase, [Char])
octal = do
    digits <- digitSequence (char '0') octDigitChar
    return (Octal, digits)

decimal :: Parser (IntegerBase, [Char])
decimal = do
    let nonzeroDigit = notFollowedBy (char '0') *> digitChar
    digits <- digitSequence nonzeroDigit digitChar
    return (Decimal, digits)

hexadecimal :: Parser (IntegerBase, [Char])
hexadecimal = do
    _ <- string "0x" <|> string "0X"
    digits <- digitSequence hexDigitChar hexDigitChar
    return (Hexadecimal, digits)

longSuffix :: Parser IntegerLength
longSuffix = do
    first <- oneOf ("lL" :: String)
    second <- optional (char first)
    return $ case second of
        Just _ -> LongLong
        Nothing -> Long

unsignedSuffix :: Parser Bool
unsignedSuffix = True <$ oneOf ("uU" :: String)

integerSuffix :: Parser IntegerSuffix
integerSuffix =
    runPermutation $
        IntegerSuffix
            <$> toPermutationWithDefault False unsignedSuffix
            <*> toPermutationWithDefault DefaultLength longSuffix

integer :: Parser IntegerLiteral
integer = do
    (base, digits) <- decimal <|> hexadecimal <|> binary <|> octal
    suffix <- integerSuffix
    return (IntegerConstant base (digitValue (integerRadix base) digits) suffix)
