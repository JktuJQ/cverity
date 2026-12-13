module Cverity.Syntax.Parser.Expression.Literal where

import Cverity.Syntax.AST.Expression (Expression (Literal))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal (literal)

literalExpression :: Parser Expression
literalExpression = Literal <$> literal
