module Cverity.Syntax.AST.Literal
    ( Literal (..)
    , IntegerBase (..)
    , IntegerSuffix (..)
    , IntegerLength (..)
    ) where

data Literal = IntegerLiteral IntegerBase Integer IntegerSuffix
    deriving (Eq, Show)

data IntegerBase
    = Binary
    | Octal
    | Decimal
    | Hexadecimal
    deriving (Eq, Show)

data IntegerSuffix = IntegerSuffix
    { isUnsigned :: Bool
    , integerLength :: IntegerLength
    }
    deriving (Eq, Show)

data IntegerLength
    = DefaultLength
    | Long
    | LongLong
    deriving (Eq, Show)
