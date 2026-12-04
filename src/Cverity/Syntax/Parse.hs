module Cverity.Syntax.Parse
    ( parseExpression
    ) where

import Cverity.Syntax.AST (Expr)
import Cverity.Syntax.Parse.Error (Error)
import Cverity.Syntax.Parse.Lexer (sc)
import Cverity.Syntax.Parse.Parser.Expression (expression)
import Data.Text (Text)
import Text.Megaparsec (ParseErrorBundle, eof, runParser)

parseExpression :: FilePath -> Text -> Either (ParseErrorBundle Text Error) Expr
parseExpression = runParser (sc *> expression <* eof)
