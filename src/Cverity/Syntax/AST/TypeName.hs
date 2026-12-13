module Cverity.Syntax.AST.TypeName where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set

import Cverity.Syntax.Keyword (Keyword (..))

data TypeSpecifier
    = VoidSpecifier
    | BoolSpecifier
    | CharSpecifier
    | ShortSpecifier
    | IntSpecifier
    | LongSpecifier
    | SignedSpecifier
    | UnsignedSpecifier
    | FloatSpecifier
    | DoubleSpecifier
    | ComplexSpecifier
    | Decimal32Specifier
    | Decimal64Specifier
    | Decimal128Specifier
    deriving (Bounded, Enum, Eq, Ord, Show)

typeSpecifierKeyword :: TypeSpecifier -> Keyword
typeSpecifierKeyword VoidSpecifier = KwVoid
typeSpecifierKeyword BoolSpecifier = KwBool
typeSpecifierKeyword CharSpecifier = KwChar
typeSpecifierKeyword ShortSpecifier = KwShort
typeSpecifierKeyword IntSpecifier = KwInt
typeSpecifierKeyword LongSpecifier = KwLong
typeSpecifierKeyword SignedSpecifier = KwSigned
typeSpecifierKeyword UnsignedSpecifier = KwUnsigned
typeSpecifierKeyword FloatSpecifier = KwFloat
typeSpecifierKeyword DoubleSpecifier = KwDouble
typeSpecifierKeyword ComplexSpecifier = KwComplex
typeSpecifierKeyword Decimal32Specifier = KwDecimal32
typeSpecifierKeyword Decimal64Specifier = KwDecimal64
typeSpecifierKeyword Decimal128Specifier = KwDecimal128

validTypeSpecifierCombinations :: Set [TypeSpecifier]
validTypeSpecifierCombinations =
    Set.fromList $
        map sort $
            [ [VoidSpecifier]
            , [BoolSpecifier]
            , [CharSpecifier]
            , [SignedSpecifier, CharSpecifier]
            , [UnsignedSpecifier, CharSpecifier]
            , [IntSpecifier]
            , [SignedSpecifier]
            , [SignedSpecifier, IntSpecifier]
            , [UnsignedSpecifier]
            , [UnsignedSpecifier, IntSpecifier]
            , [FloatSpecifier]
            , [DoubleSpecifier]
            , [LongSpecifier, DoubleSpecifier]
            , [FloatSpecifier, ComplexSpecifier]
            , [DoubleSpecifier, ComplexSpecifier]
            , [LongSpecifier, DoubleSpecifier, ComplexSpecifier]
            , [Decimal32Specifier]
            , [Decimal64Specifier]
            , [Decimal128Specifier]
            ]
                <> [ sign <> size <> base
                   | sign <- [[], [SignedSpecifier], [UnsignedSpecifier]]
                   , size <- [[ShortSpecifier], [LongSpecifier], [LongSpecifier, LongSpecifier]]
                   , base <- [[], [IntSpecifier]]
                   ]

validTypeSpecifiers :: [TypeSpecifier] -> Bool
validTypeSpecifiers specifiers = Set.member (sort specifiers) validTypeSpecifierCombinations

data TypeQualifier
    = ConstQualifier
    | RestrictQualifier
    | VolatileQualifier
    | AtomicQualifier
    deriving (Bounded, Enum, Eq, Show)

typeQualifierKeyword :: TypeQualifier -> Keyword
typeQualifierKeyword ConstQualifier = KwConst
typeQualifierKeyword RestrictQualifier = KwRestrict
typeQualifierKeyword VolatileQualifier = KwVolatile
typeQualifierKeyword AtomicQualifier = KwAtomic

newtype PointerLayer
    = PointerLayer [TypeQualifier]
    deriving (Eq, Show)

data TypeName
    = TypeName [TypeQualifier] (NonEmpty TypeSpecifier) [PointerLayer]
    deriving (Eq, Show)
