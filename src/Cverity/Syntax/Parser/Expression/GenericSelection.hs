{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression.GenericSelection where

import Control.Applicative ((<|>))
import Data.Either (partitionEithers)
import Data.List.NonEmpty qualified as NonEmpty

import Control.Monad.Combinators.NonEmpty (sepBy1)
import Text.Megaparsec (between)

import Cverity.Syntax.AST.Expression (Expression (GenericSelectionExpression))
import Cverity.Syntax.AST.Expression.GenericSelection
    ( GenericAssociation (..)
    , GenericAssociations (..)
    , GenericSelection (GenericSelection)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (KwDefault, KwGeneric))
import Cverity.Syntax.Lexer (keyword)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol)
import {-# SOURCE #-} Cverity.Syntax.Parser.Expression (expressionWithAssignment)
import Cverity.Syntax.Parser.TypeName (typeName)

genericAssociation :: Parser (Either Expression (GenericAssociation Expression))
genericAssociation = do
    target <- Nothing <$ keyword KwDefault <|> Just <$> typeName
    _ <- punctuatorSymbol ":"
    operand <- expressionWithAssignment
    return $ case target of
        Just name -> Right (TypeAssociation name operand)
        Nothing -> Left operand

genericAssociations :: Parser (GenericAssociations Expression)
genericAssociations = do
    associations <- genericAssociation `sepBy1` punctuatorSymbol ","
    case sequenceA associations of
        Right typed -> return (WithoutDefault typed)
        Left _ ->
            case partitionEithers (NonEmpty.toList associations) of
                ([fallback], typed) -> return (WithDefault typed fallback)
                _ -> fail "duplicate default association"

genericSelection :: Parser Expression
genericSelection = do
    _ <- keyword KwGeneric
    between (punctuatorSymbol "(") (punctuatorSymbol ")") $ do
        controlling <- expressionWithAssignment
        _ <- punctuatorSymbol ","
        GenericSelectionExpression . GenericSelection controlling <$> genericAssociations
