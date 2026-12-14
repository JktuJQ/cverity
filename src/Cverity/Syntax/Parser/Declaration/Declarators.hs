{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration.Declarators where

import Control.Applicative (optional)

import Cverity.Syntax.AST.Declaration.Initializer (Initializer)
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.TypeName.Specifiers (SpecifierQualifierList)
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol)
import Cverity.Syntax.Parser.Declaration.Initializer (initializer)
import Cverity.Syntax.Parser.TypeName.TypeShapes (typeShapeWith)

declarator :: Parser (TypeShape (SpecifierQualifierList Expression) Expression Identifier)
declarator = typeShapeWith identifier

initDeclaratorWith
    :: TypeShape (SpecifierQualifierList Expression) Expression Identifier
    -> Parser (TypeShape (SpecifierQualifierList Expression) Expression Identifier, Maybe (Initializer Expression))
initDeclaratorWith shape = (shape,) <$> optional (punctuatorSymbol "=" *> initializer)
