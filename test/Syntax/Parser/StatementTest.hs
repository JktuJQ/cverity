{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.StatementTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)

import Text.Megaparsec (errorBundlePretty)

import Hedgehog (Property, PropertyT, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.AST.Expression (Expression (IdentifierExpression, Literal))
import Cverity.Syntax.AST.Expression.Identifier (Identifier (Identifier))
import Cverity.Syntax.AST.Expression.Literal
    ( IntegerBase (Decimal)
    , IntegerLength (DefaultLength)
    , IntegerLiteral (IntegerConstant)
    , IntegerSuffix (IntegerSuffix)
    , Literal (IntegerLiteral)
    )
import Cverity.Syntax.AST.Statement (Statement (..))
import Cverity.Syntax.AST.Statement.Block (Block (Block), BlockItem (..))
import Cverity.Syntax.AST.Statement.Label (Label (..), LabelName (LabelName), SwitchLabel (..))
import Cverity.Syntax.AST.TypeName.Specifiers
    ( SpecifierQualifierList (SpecifierQualifierList)
    , TypeSpecifier (IntSpecifier)
    )
import Cverity.Syntax.AST.TypeName.TypeShapes (TypeShape (TypeNameSlot))
import Cverity.Syntax.Parser (parse)
import Cverity.Syntax.Parser.Statement (statement)

checkStatement :: Text -> Statement -> PropertyT IO ()
checkStatement source expected = do
    annotate (show source)
    case parse statement "<statement>" source of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right actual -> actual === expected

rejectStatement :: Text -> PropertyT IO ()
rejectStatement source = do
    annotate (show source)
    case parse statement "<statement>" source of
        Left _ -> return ()
        Right actual -> annotate (show actual) >> failure

name :: Text -> Expression
name = IdentifierExpression . Identifier

labelName :: Text -> LabelName
labelName = LabelName . Identifier

emptyStatement :: Statement
emptyStatement = ExpressionStatement Nothing

intDeclaration :: Text -> Declaration
intDeclaration spelling =
    Declaration
        (SpecifierQualifierList [] (IntSpecifier :| []))
        (Just ((TypeNameSlot (Identifier spelling), Nothing) :| []))

blocksAndLabels :: Property
blocksAndLabels = withTests 1 $ property $ do
    checkStatement ";" emptyStatement
    checkStatement "x;" (ExpressionStatement (Just (name "x")))
    checkStatement
        "again: goto again;"
        (LabeledStatement (NamedLabel (labelName "again")) (GotoStatement (labelName "again")))
    checkStatement "{ before: int x; return x; end: }" $
        CompoundStatement $
            Block
                [ BlockLabel (NamedLabel (labelName "before"))
                , BlockDeclaration (intDeclaration "x")
                , BlockStatement (ReturnStatement (Just (name "x")))
                , BlockLabel (NamedLabel (labelName "end"))
                ]
    checkStatement "return;" (ReturnStatement Nothing)

selections :: Property
selections = withTests 1 $ property $ do
    checkStatement "if (x) if (y) return; else break;" $
        IfStatement (name "x") (IfStatement (name "y") (ReturnStatement Nothing) (Just BreakStatement)) Nothing
    let one = Literal (IntegerLiteral (IntegerConstant Decimal 1 (IntegerSuffix Nothing DefaultLength)))
    let branch = CompoundStatement (Block [BlockLabel (SwitchLabel (CaseLabel one)), BlockStatement BreakStatement])
    let body = Block [BlockStatement (IfStatement (name "y") branch Nothing), BlockLabel (SwitchLabel DefaultLabel)]
    checkStatement "switch (x) { if (y) { case 1: break; } default: }" $
        SwitchStatement (name "x") (CompoundStatement body)

iterations :: Property
iterations = withTests 1 $ property $ do
    checkStatement "while (x) continue;" (WhileStatement (name "x") ContinueStatement)
    checkStatement "do ; while (x);" (DoWhileStatement emptyStatement (name "x"))
    checkStatement "for (;;) ;" (ForStatement Nothing Nothing Nothing emptyStatement)
    checkStatement "for (x; y; z) break;" $
        ForStatement (Just (Right (name "x"))) (Just (name "y")) (Just (name "z")) BreakStatement
    checkStatement "for (int i; i; i) continue;" $
        ForStatement (Just (Left (intDeclaration "i"))) (Just (name "i")) (Just (name "i")) ContinueStatement

malformedStatements :: Property
malformedStatements =
    withTests 1 $
        property $
            traverse_
                rejectStatement
                ["return x", "do ; while (x)", "if (x) else ;", "for (int i i; i) ;", "goto default;", "end:", "{ int x;"]

tests :: TestTree
tests =
    testGroup
        "Statements"
        [ testPropertyNamed "Parses blocks and labels" "blocksAndLabels" blocksAndLabels
        , testPropertyNamed "Parses if and switch" "selections" selections
        , testPropertyNamed "Parses loops" "iterations" iterations
        , testPropertyNamed "Rejects malformed statements" "malformedStatements" malformedStatements
        ]
