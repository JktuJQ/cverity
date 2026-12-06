module Cverity.Syntax.Lexer.Literal where

import Control.Applicative ((<|>))

import Cverity.Syntax.AST.Literal (Literal)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Character (character)
import Cverity.Syntax.Lexer.Literal.Number (number)

literal :: Parser Literal
literal = number <|> character
