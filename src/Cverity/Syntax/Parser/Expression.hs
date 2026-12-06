module Cverity.Syntax.Parser.Expression where

import Control.Monad.Combinators.Expr (makeExprParser)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.Expression.Operator (operatorTable)
import Cverity.Syntax.Parser.Expression.Primary (primary)

expression :: Parser Expression
expression = makeExprParser (primary expression) operatorTable
