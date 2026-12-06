{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Number.Integer where

import Control.Applicative (optional, (<|>))
import Control.Applicative.Permutations (runPermutation, toPermutationWithDefault)
import Text.Megaparsec (notFollowedBy, oneOf)
import Text.Megaparsec.Char (binDigitChar, char, digitChar, hexDigitChar, octDigitChar, string)

import Cverity.Syntax.AST.Expression.Literal
    ( IntegerBase (..)
    , IntegerLength (..)
    , IntegerLiteral (..)
    , IntegerSuffix (..)
    , UnsignedSuffix (..)
    , integerDigitValue
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Number.Digits (digitSequence)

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
    first <- oneOf ['l', 'L']
    second <- optional (char first)
    return $ case second of
        Just _ -> LongLong
        Nothing -> Long

bitPreciseSuffix :: Parser IntegerLength
bitPreciseSuffix = BitPrecise <$ (string "wb" <|> string "WB")

unsignedSuffix :: Parser UnsignedSuffix
unsignedSuffix = UnsignedSuffix <$ oneOf ['u', 'U']

integerSuffix :: Parser IntegerSuffix
integerSuffix =
    runPermutation $
        IntegerSuffix
            <$> toPermutationWithDefault Nothing (Just <$> unsignedSuffix)
            <*> toPermutationWithDefault DefaultLength (longSuffix <|> bitPreciseSuffix)

integerConstant :: Parser IntegerLiteral
integerConstant = do
    (base, digits) <- decimal <|> hexadecimal <|> binary <|> octal
    suffix <- integerSuffix
    return (IntegerConstant base (integerDigitValue base digits) suffix)
