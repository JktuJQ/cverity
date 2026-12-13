module Cverity.Syntax.AST.Expression.Literal where

import Data.Char (digitToInt)

digitValue :: Integer -> [Char] -> Integer
digitValue radix = foldl' (\value digit -> value * radix + toInteger (digitToInt digit)) 0

data IntegerBase
    = Binary
    | Octal
    | Decimal
    | Hexadecimal
    deriving (Eq, Show)

integerRadix :: IntegerBase -> Integer
integerRadix Binary = 2
integerRadix Octal = 8
integerRadix Decimal = 10
integerRadix Hexadecimal = 16

integerDigitValue :: IntegerBase -> [Char] -> Integer
integerDigitValue = digitValue . integerRadix

data IntegerLength
    = DefaultLength
    | Long
    | LongLong
    | BitPrecise
    deriving (Eq, Show)

data UnsignedSuffix
    = UnsignedSuffix
    deriving (Eq, Show)

data IntegerSuffix
    = IntegerSuffix (Maybe UnsignedSuffix) IntegerLength
    deriving (Eq, Show)

data FloatingBase
    = DecimalFloating
    | HexadecimalFloating
    deriving (Eq, Show)

floatingRadix :: FloatingBase -> Integer
floatingRadix DecimalFloating = 10
floatingRadix HexadecimalFloating = 16

floatingDigitValue :: FloatingBase -> [Char] -> Integer
floatingDigitValue = digitValue . floatingRadix

floatingExponentPerDigit :: FloatingBase -> Integer
floatingExponentPerDigit DecimalFloating = 1
floatingExponentPerDigit HexadecimalFloating = 4

data FloatingSuffix
    = DefaultFloating
    | FloatSuffix
    | LongDoubleSuffix
    | Decimal32Suffix
    | Decimal64Suffix
    | Decimal128Suffix
    deriving (Eq, Show)

data IntegerLiteral
    = IntegerConstant IntegerBase Integer IntegerSuffix
    deriving (Eq, Show)

data FloatingLiteral
    = FloatingConstant FloatingBase Integer Integer FloatingSuffix
    deriving (Eq, Show)

data QuotedCharacter
    = SourceCharacter Char
    | SimpleEscape Char
    | NumericEscape Integer
    | UniversalCharacterName Integer
    deriving (Eq, Show)

data EncodingPrefix
    = Utf8
    | Utf16
    | Utf32
    | Wide
    deriving (Eq, Ord, Show)

data CharacterLiteral
    = CharacterConstant (Maybe EncodingPrefix) [QuotedCharacter]
    deriving (Eq, Show)

data StringLiteral
    = StringConstant (Maybe EncodingPrefix) [QuotedCharacter]
    deriving (Eq, Show)

data Literal
    = IntegerLiteral IntegerLiteral
    | FloatingLiteral FloatingLiteral
    | CharacterLiteral CharacterLiteral
    | StringLiteral StringLiteral
    | BooleanLiteral Bool
    | NullptrLiteral
    deriving (Eq, Show)
