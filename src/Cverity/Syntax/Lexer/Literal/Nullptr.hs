{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Nullptr where

import Cverity.Syntax.AST.Literal (Literal (NullptrLiteral))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (keyword)

nullptrLiteral :: Parser Literal
nullptrLiteral = NullptrLiteral <$ keyword "nullptr"
