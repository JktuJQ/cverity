module Cverity.Syntax.AST.Declaration.Declarator where

import Data.List.NonEmpty (NonEmpty)

import Cverity.Syntax.AST.TypeName (PointerLayer, TypeQualifier, TypeSpecifier)

data ArrayBound expression
    = OmittedBound
    | ExpressionBound expression
    | StaticBound expression
    | UnspecifiedVariableBound
    deriving (Eq, Show)

data ArrayDeclarator expression name
    = ArrayDeclarator (Declarator expression name) [TypeQualifier] (ArrayBound expression)
    deriving (Eq, Show)

data ParameterDeclarator expression name
    = NamedParameter (Declarator expression name)
    | UnnamedParameter (Maybe (Declarator expression ()))
    deriving (Eq, Show)

data Parameter expression name
    = Parameter [TypeQualifier] (NonEmpty TypeSpecifier) (ParameterDeclarator expression name)
    deriving (Eq, Show)

data FunctionParameters expression name
    = FixedParameters [Parameter expression name]
    | VariadicParameters [Parameter expression name]
    deriving (Eq, Show)

data FunctionDeclarator expression name
    = FunctionDeclarator (Declarator expression name) (FunctionParameters expression name)
    deriving (Eq, Show)

data Declarator expression name
    = DeclaratorName name
    | PointerDeclarator (NonEmpty PointerLayer) (Declarator expression name)
    | Array (ArrayDeclarator expression name)
    | Function (FunctionDeclarator expression name)
    deriving (Eq, Show)

data InitDeclarator expression name
    = InitDeclarator (Declarator expression name) (Maybe expression)
    deriving (Eq, Show)
