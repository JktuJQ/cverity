module Cverity.Syntax.Parser
    ( parseExpression
    ) where

import Cverity.Syntax.AST (Expr)
import Cverity.Syntax.Error (Error)
import Cverity.Syntax.Lexer (sc)
import Cverity.Syntax.Parser.Expression (expression)
import Data.Text (Text)
import Text.Megaparsec (ParseErrorBundle, eof, runParser)

parseExpression :: FilePath -> Text -> Either (ParseErrorBundle Text Error) Expr
parseExpression = runParser (sc *> expression <* eof)
