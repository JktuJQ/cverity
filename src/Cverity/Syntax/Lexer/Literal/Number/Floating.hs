{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Number.Floating where

import Control.Applicative (optional, (<|>))
import Control.Monad (void)
import Data.Maybe (fromMaybe)

import Text.Megaparsec (oneOf, try)
import Text.Megaparsec.Char (char, digitChar, hexDigitChar, string)

import Cverity.Syntax.AST.Expression.Literal
    ( FloatingBase (..)
    , FloatingLiteral (..)
    , FloatingSuffix (..)
    , IntegerBase (Decimal)
    , floatingDigitValue
    , floatingExponentPerDigit
    , integerDigitValue
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Number.Digits (digitSequence)

floatingMarker :: [Char] -> [Char] -> Parser Char
floatingMarker exponentMarkers whole =
    case whole of
        [] -> char '.'
        _ -> oneOf ('.' : exponentMarkers)

fractionalDigits :: Parser Char -> [Char] -> Char -> Parser [Char]
fractionalDigits digit whole marker = do
    let digits = digitSequence digit digit
    case (marker, whole) of
        ('.', []) -> digits
        ('.', _) -> fromMaybe [] <$> optional digits
        _ -> return []

exponentValue :: Parser Integer
exponentValue = do
    sign <- optional (oneOf ['+', '-'])
    digits <- digitSequence digitChar digitChar
    let magnitude = integerDigitValue Decimal digits
    return (if sign == Just '-' then negate magnitude else magnitude)

floatingExponent :: FloatingBase -> Char -> Parser Integer
floatingExponent base marker =
    case (base, marker) of
        (DecimalFloating, '.') -> fromMaybe 0 <$> optional (oneOf ['e', 'E'] *> exponentValue)
        (HexadecimalFloating, '.') -> oneOf ['p', 'P'] *> exponentValue
        _ -> exponentValue

floatingSuffix :: FloatingBase -> Parser FloatingSuffix
floatingSuffix base = do
    let commonSuffix =
            FloatSuffix <$ oneOf ['f', 'F']
                <|> LongDoubleSuffix <$ oneOf ['l', 'L']
                <|> return DefaultFloating
    case base of
        DecimalFloating ->
            Decimal32Suffix <$ (string "df" <|> string "DF")
                <|> Decimal64Suffix <$ (string "dd" <|> string "DD")
                <|> Decimal128Suffix <$ (string "dl" <|> string "DL")
                <|> commonSuffix
        HexadecimalFloating -> commonSuffix

floatingWith :: FloatingBase -> Parser FloatingLiteral
floatingWith base = do
    let (prefix, digit, exponentMarkers) = case base of
            DecimalFloating -> (return (), digitChar, ['e', 'E'])
            HexadecimalFloating -> (void (string "0x" <|> string "0X"), hexDigitChar, ['p', 'P'])
    (whole, marker) <- try $ do
        _ <- prefix
        whole <- fromMaybe [] <$> optional (digitSequence digit digit)
        marker <- floatingMarker exponentMarkers whole
        return (whole, marker)

    fraction <- fractionalDigits digit whole marker
    power <- floatingExponent base marker
    suffix <- floatingSuffix base
    let coefficient = floatingDigitValue base (whole ++ fraction)
    let adjustedPower = power - floatingExponentPerDigit base * toInteger (length fraction)
    return (FloatingConstant base coefficient adjustedPower suffix)

decimalFloating :: Parser FloatingLiteral
decimalFloating = floatingWith DecimalFloating

hexadecimalFloating :: Parser FloatingLiteral
hexadecimalFloating = floatingWith HexadecimalFloating

floatingConstant :: Parser FloatingLiteral
floatingConstant = hexadecimalFloating <|> decimalFloating
