{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Statement where

import Control.Applicative (many, optional, (<|>))

import Text.Megaparsec (try)

import Cverity.Syntax.AST.Statement (Statement (..))
import Cverity.Syntax.AST.Statement.Block (Block (Block), BlockItem (..))
import Cverity.Syntax.AST.Statement.Label (Label (..), LabelName (LabelName), SwitchLabel (..))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (..))
import Cverity.Syntax.Lexer (keyword)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator
    ( BracketPair (Braces, Parentheses)
    , bracketed
    , punctuatorSymbol
    , terminated
    )
import Cverity.Syntax.Parser.Declaration (declaration)
import Cverity.Syntax.Parser.Expression (expression, expressionWithConditional)

label :: Parser Label
label =
    (SwitchLabel . CaseLabel <$> (keyword KwCase *> expressionWithConditional) <* punctuatorSymbol ":")
        <|> (SwitchLabel DefaultLabel <$ (keyword KwDefault *> punctuatorSymbol ":"))
        <|> try (NamedLabel . LabelName <$> identifier <* punctuatorSymbol ":")

blockItem :: Parser (BlockItem Statement)
blockItem =
    BlockLabel <$> label
        <|> BlockDeclaration <$> declaration
        <|> BlockStatement <$> unlabeledStatement

block :: Parser (Block Statement)
block = Block <$> bracketed Braces (many blockItem)

ifStatement :: Parser Statement
ifStatement = do
    condition <- keyword KwIf *> bracketed Parentheses expression
    body <- statement
    alternative <- optional (keyword KwElse *> statement)
    return (IfStatement condition body alternative)

switchStatement :: Parser Statement
switchStatement = SwitchStatement <$> (keyword KwSwitch *> bracketed Parentheses expression) <*> statement

whileStatement :: Parser Statement
whileStatement = WhileStatement <$> (keyword KwWhile *> bracketed Parentheses expression) <*> statement

doWhileStatement :: Parser Statement
doWhileStatement = do
    body <- keyword KwDo *> statement
    condition <- terminated (keyword KwWhile *> bracketed Parentheses expression)
    return (DoWhileStatement body condition)

forStatement :: Parser Statement
forStatement = do
    _ <- keyword KwFor
    (initial, condition, step) <- bracketed Parentheses $ do
        initial <- Just . Left <$> declaration <|> fmap Right <$> terminated (optional expression)
        condition <- terminated (optional expression)
        step <- optional expression
        return (initial, condition, step)
    ForStatement initial condition step <$> statement

gotoStatement :: Parser Statement
gotoStatement = GotoStatement . LabelName <$> terminated (keyword KwGoto *> identifier)

continueStatement :: Parser Statement
continueStatement = ContinueStatement <$ terminated (keyword KwContinue)

breakStatement :: Parser Statement
breakStatement = BreakStatement <$ terminated (keyword KwBreak)

returnStatement :: Parser Statement
returnStatement = ReturnStatement <$> terminated (keyword KwReturn *> optional expression)

expressionStatement :: Parser Statement
expressionStatement = ExpressionStatement <$> terminated (optional expression)

labeledStatement :: Parser Statement
labeledStatement = LabeledStatement <$> label <*> statement

unlabeledStatement :: Parser Statement
unlabeledStatement =
    CompoundStatement <$> block
        <|> ifStatement
        <|> switchStatement
        <|> whileStatement
        <|> doWhileStatement
        <|> forStatement
        <|> gotoStatement
        <|> continueStatement
        <|> breakStatement
        <|> returnStatement
        <|> expressionStatement

statement :: Parser Statement
statement = labeledStatement <|> unlabeledStatement
