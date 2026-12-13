module Cverity.Syntax.AST.TypeName.TypeShapes where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Qualifiers (PointerLayer, TypeQualifier)
import Cverity.Syntax.AST.TypeName.Specifiers (TypeSpecifier)

data PointerShape expression name
    = PointerShape (NonEmpty PointerLayer) (TypeShape expression name)
    deriving (Eq, Show)

data ArrayBound expression
    = OmittedBound
    | ExpressionBound expression
    | StaticBound expression
    | UnspecifiedVariableBound
    deriving (Eq, Show)

data ArrayShape expression name
    = ArrayShape (TypeShape expression name) [TypeQualifier] (ArrayBound expression)
    deriving (Eq, Show)

data ParameterShape expression
    = NamedParameter (TypeShape expression Identifier)
    | UnnamedParameter (Maybe (TypeShape expression ()))
    deriving (Eq, Show)

data Parameter expression
    = Parameter [TypeQualifier] (NonEmpty TypeSpecifier) (ParameterShape expression)
    deriving (Eq, Show)

data FunctionParameters expression
    = FixedParameters [Parameter expression]
    | VariadicParameters [Parameter expression]
    deriving (Eq, Show)

data FunctionShape expression name
    = FunctionShape (TypeShape expression name) (FunctionParameters expression)
    deriving (Eq, Show)

data TypeShape expression name
    = TypeNameSlot name
    | Pointer (PointerShape expression name)
    | Array (ArrayShape expression name)
    | Function (FunctionShape expression name)
    deriving (Eq, Show)
