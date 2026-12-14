module Cverity.Syntax.AST.TypeName.Specifiers where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Qualifiers (TypeQualifier)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)
import Cverity.Syntax.Keyword (Keyword (..))

data SpecifierQualifierList expression
    = SpecifierQualifierList [TypeQualifier] (NonEmpty (TypeSpecifier expression))
    deriving (Eq, Show)

data Field expression
    = NamedField (TypeShape (SpecifierQualifierList expression) expression Identifier)
    | BitField (Maybe (TypeShape (SpecifierQualifierList expression) expression Identifier)) expression
    deriving (Eq, Show)

data FieldGroup expression
    = FieldGroup
        (SpecifierQualifierList expression)
        (Maybe (NonEmpty (Field expression)))
    deriving (Eq, Show)

data StructOrUnionSpecifier expression
    = StructOrUnionReference Identifier
    | StructOrUnionDefinition (Maybe Identifier) (NonEmpty (FieldGroup expression))
    deriving (Eq, Show)

data Enumerator expression
    = Enumerator Identifier (Maybe expression)
    deriving (Eq, Show)

data EnumSpecifier expression
    = EnumReference Identifier
    | EnumForwardDeclaration Identifier (SpecifierQualifierList expression)
    | EnumDefinition
        (Maybe Identifier)
        (Maybe (SpecifierQualifierList expression))
        (NonEmpty (Enumerator expression))
    deriving (Eq, Show)

data TypeSpecifier expression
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
    | BitIntSpecifier expression
    | StructSpecifier (StructOrUnionSpecifier expression)
    | UnionSpecifier (StructOrUnionSpecifier expression)
    | EnumSpecifier (EnumSpecifier expression)
    deriving (Eq, Show)

typeSpecifierKeyword :: TypeSpecifier expression -> Keyword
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
typeSpecifierKeyword (BitIntSpecifier _) = KwBitInt
typeSpecifierKeyword (StructSpecifier _) = KwStruct
typeSpecifierKeyword (UnionSpecifier _) = KwUnion
typeSpecifierKeyword (EnumSpecifier _) = KwEnum

validTypeSpecifierCombinations :: Set [Keyword]
validTypeSpecifierCombinations =
    Set.fromList $
        map sort $
            [ [KwVoid]
            , [KwBool]
            , [KwChar]
            , [KwSigned, KwChar]
            , [KwUnsigned, KwChar]
            , [KwInt]
            , [KwSigned]
            , [KwSigned, KwInt]
            , [KwUnsigned]
            , [KwUnsigned, KwInt]
            , [KwFloat]
            , [KwDouble]
            , [KwLong, KwDouble]
            , [KwFloat, KwComplex]
            , [KwDouble, KwComplex]
            , [KwLong, KwDouble, KwComplex]
            , [KwDecimal32]
            , [KwDecimal64]
            , [KwDecimal128]
            , [KwBitInt]
            , [KwSigned, KwBitInt]
            , [KwUnsigned, KwBitInt]
            , [KwStruct]
            , [KwUnion]
            , [KwEnum]
            ]
                <> [ sign <> size <> base
                   | sign <- [[], [KwSigned], [KwUnsigned]]
                   , size <- [[KwShort], [KwLong], [KwLong, KwLong]]
                   , base <- [[], [KwInt]]
                   ]

validTypeSpecifiers :: [TypeSpecifier expression] -> Bool
validTypeSpecifiers specifiers = Set.member (sort (map typeSpecifierKeyword specifiers)) validTypeSpecifierCombinations
