{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Literal.Nullptr where

import Cverity.Syntax.AST.Expression.Literal (Literal (NullptrLiteral))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (KwNullptr))
import Cverity.Syntax.Lexer (keyword)

nullptrLiteral :: Parser Literal
nullptrLiteral = NullptrLiteral <$ keyword KwNullptr
