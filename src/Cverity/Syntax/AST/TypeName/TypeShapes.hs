module Cverity.Syntax.AST.TypeName.TypeShapes where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Qualifiers (PointerLayer, TypeQualifier)

data PointerShape specifiers expression name
    = PointerShape (NonEmpty PointerLayer) (TypeShape specifiers expression name)
    deriving (Eq, Show)

data ArrayBound expression
    = OmittedBound
    | ExpressionBound expression
    | StaticBound expression
    | UnspecifiedVariableBound
    deriving (Eq, Show)

data ArrayShape specifiers expression name
    = ArrayShape (TypeShape specifiers expression name) [TypeQualifier] (ArrayBound expression)
    deriving (Eq, Show)

data ParameterShape specifiers expression
    = NamedParameter (TypeShape specifiers expression Identifier)
    | UnnamedParameter (Maybe (TypeShape specifiers expression ()))
    deriving (Eq, Show)

data Parameter specifiers expression
    = Parameter specifiers (ParameterShape specifiers expression)
    deriving (Eq, Show)

data FunctionParameters specifiers expression
    = FixedParameters [Parameter specifiers expression]
    | VariadicParameters [Parameter specifiers expression]
    deriving (Eq, Show)

data FunctionShape specifiers expression name
    = FunctionShape (TypeShape specifiers expression name) (FunctionParameters specifiers expression)
    deriving (Eq, Show)

data TypeShape specifiers expression name
    = TypeNameSlot name
    | Pointer (PointerShape specifiers expression name)
    | Array (ArrayShape specifiers expression name)
    | Function (FunctionShape specifiers expression name)
    deriving (Eq, Show)
