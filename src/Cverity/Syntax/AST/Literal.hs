module Cverity.Syntax.AST.Literal
    ( IntegerBase (..)
    , integerRadix
    , IntegerLength (..)
    , IntegerSuffix (..)
    , IntegerLiteral (..)
    , FloatingBase (..)
    , floatingRadix
    , floatingExponentPerDigit
    , FloatingSuffix (..)
    , FloatingLiteral (..)
    , Literal (..)
    ) where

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

data IntegerLength
    = DefaultLength
    | Long
    | LongLong
    deriving (Eq, Show)

data IntegerSuffix = IntegerSuffix
    { isUnsigned :: Bool
    , integerLength :: IntegerLength
    }
    deriving (Eq, Show)

data FloatingBase
    = DecimalFloating
    | HexadecimalFloating
    deriving (Eq, Show)

floatingRadix :: FloatingBase -> Integer
floatingRadix DecimalFloating = 10
floatingRadix HexadecimalFloating = 16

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

data IntegerLiteral = IntegerConstant IntegerBase Integer IntegerSuffix
    deriving (Eq, Show)

data FloatingLiteral = FloatingConstant FloatingBase Integer Integer FloatingSuffix
    deriving (Eq, Show)

data Literal
    = IntegerLiteral IntegerLiteral
    | FloatingLiteral FloatingLiteral
    deriving (Eq, Show)
