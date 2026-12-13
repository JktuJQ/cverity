{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration.Initializer where

import Control.Applicative (optional, some, (<|>))
import Data.Maybe (fromMaybe)

import Text.Megaparsec (between, sepEndBy)

import Cverity.Syntax.AST.Declaration.Initializer
    ( Designator (..)
    , Initializer (..)
    , InitializerList (InitializerList)
    )
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol)
import {-# SOURCE #-} Cverity.Syntax.Parser.Expression (expressionWithAssignment, expressionWithConditional)

designator :: Parser (Designator Expression)
designator =
    MemberDesignator <$> (punctuatorSymbol "." *> identifier)
        <|> ArrayDesignator <$> between (punctuatorSymbol "[") (punctuatorSymbol "]") expressionWithConditional

initializerEntry :: Parser ([Designator Expression], Initializer Expression)
initializerEntry = do
    designation <- optional (some designator <* punctuatorSymbol "=")
    value <- initializer
    return (fromMaybe [] designation, value)

initializerList :: Parser (InitializerList Expression)
initializerList =
    InitializerList
        <$> between
            (punctuatorSymbol "{")
            (punctuatorSymbol "}")
            (initializerEntry `sepEndBy` punctuatorSymbol ",")

initializer :: Parser (Initializer Expression)
initializer = BracedInitializer <$> initializerList <|> ExpressionInitializer <$> expressionWithAssignment
