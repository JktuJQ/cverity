module Cverity.Syntax.Lexer.Literal
    ( literal
    ) where

import Cverity.Syntax.AST.Literal (Literal)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Number (number)

literal :: Parser Literal
literal = number
