{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration where

import Control.Applicative (many, optional)
import Data.List.NonEmpty (NonEmpty ((:|)))

import Cverity.Syntax.AST.Declaration
    ( Declaration (Declaration)
    , Declarator (Declarator)
    , InitDeclarator (InitDeclarator)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (symbol, terminated)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Parser.Expression.Operator (expressionWithAssignment, operatorSymbol)
import Cverity.Syntax.Parser.TypeName (pointerLayer, typeSpecifiersStartingWith, typeWord)

declarator :: Parser Declarator
declarator = Declarator <$> many pointerLayer <*> identifier

initDeclarator :: Parser InitDeclarator
initDeclarator = InitDeclarator <$> declarator <*> optional (operatorSymbol "=" *> expressionWithAssignment)

declaration :: Parser Declaration
declaration = terminated $ do
    (qualifiers, specifiers) <- typeSpecifiersStartingWith typeWord
    first <- initDeclarator
    rest <- many (symbol "," *> initDeclarator)
    return (Declaration qualifiers specifiers (first :| rest))
