module Cverity.Syntax.AST.TypeName.Qualifiers where

import Cverity.Syntax.Keyword (Keyword (..))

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
