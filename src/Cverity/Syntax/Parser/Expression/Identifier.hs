module Cverity.Syntax.Parser.Expression.Identifier where

import Cverity.Syntax.AST.Expression (Expression (IdentifierExpression))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Identifier (identifier)

identifierExpression :: Parser Expression
identifierExpression = IdentifierExpression <$> identifier
