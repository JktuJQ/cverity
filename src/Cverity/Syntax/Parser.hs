module Cverity.Syntax.Parser where

import Data.Text (Text)

import Text.Megaparsec (ParseErrorBundle, eof, runParser)

import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Error (Error)
import Cverity.Syntax.Lexer (sc)
import Cverity.Syntax.Parser.Expression (expression)

parseExpression :: FilePath -> Text -> Either (ParseErrorBundle Text Error) Expression
parseExpression = runParser (sc *> expression <* eof)
