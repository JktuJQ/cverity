module Cverity.Syntax.Parser.Expression.CompoundLiteral where

import Control.Applicative (many, (<|>))
import Control.Monad (unless)

import Cverity.Syntax.AST.Expression (Expression (CompoundLiteralExpression))
import Cverity.Syntax.AST.Expression.CompoundLiteral
    ( CompoundLiteral (CompoundLiteral)
    , CompoundStorage (..)
    , validCompoundStorage
    )
import Cverity.Syntax.AST.TypeName (TypeName)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (KwConstexpr, KwRegister, KwStatic, KwThreadLocal))
import Cverity.Syntax.Lexer (keyword)
import Cverity.Syntax.Parser.Declaration.Initializer (initializerList)
import Cverity.Syntax.Parser.TypeName (typeName)

compoundStorage :: Parser CompoundStorage
compoundStorage =
    ConstexprStorage <$ keyword KwConstexpr
        <|> StaticStorage <$ keyword KwStatic
        <|> RegisterStorage <$ keyword KwRegister
        <|> ThreadLocalStorage <$ keyword KwThreadLocal

compoundLiteralType :: Parser ([CompoundStorage], TypeName Expression)
compoundLiteralType = do
    storage <- many compoundStorage
    unless
        (validCompoundStorage storage)
        (fail "invalid combination of compound literal storage-class specifiers")
    target <- typeName
    return (storage, target)

compoundLiteral :: [CompoundStorage] -> TypeName Expression -> Parser Expression
compoundLiteral storage target =
    CompoundLiteralExpression . CompoundLiteral storage target <$> initializerList
