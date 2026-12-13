module Cverity.Syntax.AST.Expression.CompoundLiteral where

import Data.List (sort)
import Data.Set (Set)
import Data.Set qualified as Set

import Cverity.Syntax.AST.Declaration.Initializer (InitializerList)
import Cverity.Syntax.AST.TypeName (TypeName)

data CompoundStorage
    = ConstexprStorage
    | StaticStorage
    | RegisterStorage
    | ThreadLocalStorage
    deriving (Eq, Ord, Show)

validCompoundStorageCombinations :: Set [CompoundStorage]
validCompoundStorageCombinations =
    Set.fromList $
        map
            sort
            [ []
            , [ConstexprStorage]
            , [StaticStorage]
            , [RegisterStorage]
            , [ThreadLocalStorage]
            , [StaticStorage, ConstexprStorage]
            , [RegisterStorage, ConstexprStorage]
            , [StaticStorage, ThreadLocalStorage]
            ]

validCompoundStorage :: [CompoundStorage] -> Bool
validCompoundStorage specifiers = Set.member (sort specifiers) validCompoundStorageCombinations

data CompoundLiteral expression
    = CompoundLiteral [CompoundStorage] (TypeName expression) (InitializerList expression)
    deriving (Eq, Show)
