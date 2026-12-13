module Cverity.Syntax.Lexer.Literal where

import Control.Applicative ((<|>))

import Cverity.Syntax.AST.Expression.Literal (Literal)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Bool (booleanLiteral)
import Cverity.Syntax.Lexer.Literal.Character (characterLiteral)
import Cverity.Syntax.Lexer.Literal.Nullptr (nullptrLiteral)
import Cverity.Syntax.Lexer.Literal.Number (numberLiteral)
import Cverity.Syntax.Lexer.Literal.String (stringLiteral)

literal :: Parser Literal
literal =
    numberLiteral <|> characterLiteral <|> stringLiteral <|> booleanLiteral <|> nullptrLiteral
