{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration where

import Control.Applicative (many, optional)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.AST.Declaration.Declarator
    ( Declarator (DeclaratorName, PointerDeclarator)
    , InitDeclarator (InitDeclarator)
    )
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (symbol, terminated)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Parser.Expression.Operator (expressionWithAssignment, operatorSymbol)
import Cverity.Syntax.Parser.TypeName (pointerLayer, typeSpecifiersStartingWith, typeWord)

declarator :: Parser (Declarator Expression Identifier)
declarator = do
    pointers <- many pointerLayer
    name <- DeclaratorName <$> identifier
    case pointers of
        [] -> return name
        first : rest -> return (PointerDeclarator (first :| rest) name)

initDeclarator :: Parser (InitDeclarator Expression Identifier)
initDeclarator = InitDeclarator <$> declarator <*> optional (operatorSymbol "=" *> expressionWithAssignment)

declaration :: Parser Declaration
declaration = terminated $ do
    (qualifiers, specifiers) <- typeSpecifiersStartingWith typeWord
    first <- initDeclarator
    rest <- many (symbol "," *> initDeclarator)
    return (Declaration qualifiers specifiers (first :| rest))
