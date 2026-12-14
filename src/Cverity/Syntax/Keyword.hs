{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Keyword where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

data Keyword
    = KwIf
    | KwElse
    | KwSwitch
    | KwCase
    | KwDefault
    | KwWhile
    | KwDo
    | KwFor
    | KwBreak
    | KwContinue
    | KwGoto
    | KwReturn
    | KwVoid
    | KwBool
    | KwChar
    | KwShort
    | KwInt
    | KwLong
    | KwSigned
    | KwUnsigned
    | KwFloat
    | KwDouble
    | KwBitInt
    | KwComplex
    | KwImaginary
    | KwDecimal32
    | KwDecimal64
    | KwDecimal128
    | KwStruct
    | KwUnion
    | KwEnum
    | KwConst
    | KwRestrict
    | KwVolatile
    | KwAtomic
    | KwAuto
    | KwConstexpr
    | KwExtern
    | KwRegister
    | KwStatic
    | KwThreadLocal
    | KwTypedef
    | KwInline
    | KwNoreturn
    | KwAlignas
    | KwStaticAssert
    | KwSizeof
    | KwAlignof
    | KwTypeof
    | KwTypeofUnqual
    | KwGeneric
    | KwFalse
    | KwTrue
    | KwNullptr
    deriving (Bounded, Enum, Eq, Ord, Show)

keywordText :: Keyword -> Text
keywordText KwIf = "if"
keywordText KwElse = "else"
keywordText KwSwitch = "switch"
keywordText KwCase = "case"
keywordText KwDefault = "default"
keywordText KwWhile = "while"
keywordText KwDo = "do"
keywordText KwFor = "for"
keywordText KwBreak = "break"
keywordText KwContinue = "continue"
keywordText KwGoto = "goto"
keywordText KwReturn = "return"
keywordText KwVoid = "void"
keywordText KwBool = "bool"
keywordText KwChar = "char"
keywordText KwShort = "short"
keywordText KwInt = "int"
keywordText KwLong = "long"
keywordText KwSigned = "signed"
keywordText KwUnsigned = "unsigned"
keywordText KwFloat = "float"
keywordText KwDouble = "double"
keywordText KwBitInt = "_BitInt"
keywordText KwComplex = "_Complex"
keywordText KwImaginary = "_Imaginary"
keywordText KwDecimal32 = "_Decimal32"
keywordText KwDecimal64 = "_Decimal64"
keywordText KwDecimal128 = "_Decimal128"
keywordText KwStruct = "struct"
keywordText KwUnion = "union"
keywordText KwEnum = "enum"
keywordText KwConst = "const"
keywordText KwRestrict = "restrict"
keywordText KwVolatile = "volatile"
keywordText KwAtomic = "_Atomic"
keywordText KwAuto = "auto"
keywordText KwConstexpr = "constexpr"
keywordText KwExtern = "extern"
keywordText KwRegister = "register"
keywordText KwStatic = "static"
keywordText KwThreadLocal = "thread_local"
keywordText KwTypedef = "typedef"
keywordText KwInline = "inline"
keywordText KwNoreturn = "_Noreturn"
keywordText KwAlignas = "alignas"
keywordText KwStaticAssert = "static_assert"
keywordText KwSizeof = "sizeof"
keywordText KwAlignof = "alignof"
keywordText KwTypeof = "typeof"
keywordText KwTypeofUnqual = "typeof_unqual"
keywordText KwGeneric = "_Generic"
keywordText KwFalse = "false"
keywordText KwTrue = "true"
keywordText KwNullptr = "nullptr"

keywordAlternatives :: Keyword -> [Text]
keywordAlternatives KwAlignas = ["_Alignas"]
keywordAlternatives KwAlignof = ["_Alignof"]
keywordAlternatives KwBool = ["_Bool"]
keywordAlternatives KwStaticAssert = ["_Static_assert"]
keywordAlternatives KwThreadLocal = ["_Thread_local"]
keywordAlternatives _ = []

keywordSpellings :: Set Text
keywordSpellings =
    Set.fromList (concatMap (\word -> keywordText word : keywordAlternatives word) [minBound .. maxBound])
