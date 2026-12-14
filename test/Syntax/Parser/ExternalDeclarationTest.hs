{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.ExternalDeclarationTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)

import Hedgehog (Property, PropertyT, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (errorBundlePretty)

import Cverity.Syntax.AST.Declaration (Declaration (Declaration))
import Cverity.Syntax.AST.Expression (Expression (IdentifierExpression))
import Cverity.Syntax.AST.Expression.Identifier (Identifier (Identifier))
import Cverity.Syntax.AST.ExternalDeclaration (ExternalDeclaration (..))
import Cverity.Syntax.AST.ExternalDeclaration.FunctionDefinition (FunctionDefinition (FunctionDefinition))
import Cverity.Syntax.AST.Statement (Statement (ReturnStatement))
import Cverity.Syntax.AST.Statement.Block (Block (Block), BlockItem (BlockStatement))
import Cverity.Syntax.AST.TypeName.Qualifiers (PointerLayer (PointerLayer))
import Cverity.Syntax.AST.TypeName.Specifiers
    ( SpecifierQualifierList (SpecifierQualifierList)
    , StructOrUnionSpecifier (StructOrUnionReference)
    , TypeSpecifier (IntSpecifier, StructSpecifier)
    )
import Cverity.Syntax.AST.TypeName.TypeShapes
    ( FunctionParameters (FixedParameters)
    , FunctionShape (FunctionShape)
    , Parameter (Parameter)
    , ParameterShape (NamedParameter)
    , PointerShape (PointerShape)
    , TypeShape (Function, Pointer, TypeNameSlot)
    )
import Cverity.Syntax.Parser (parse)
import Cverity.Syntax.Parser.ExternalDeclaration (externalDeclaration)

checkExternal :: Text -> ExternalDeclaration -> PropertyT IO ()
checkExternal source expected = do
    annotate (show source)
    case parse externalDeclaration "<external-declaration>" source of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right actual -> actual === expected

rejectExternal :: Text -> PropertyT IO ()
rejectExternal source = do
    annotate (show source)
    case parse externalDeclaration "<external-declaration>" source of
        Left _ -> return ()
        Right actual -> annotate (show actual) >> failure

externalItems :: Property
externalItems = withTests 1 $ property $ do
    let int = SpecifierQualifierList [] (IntSpecifier :| [])
    let argument = Parameter int (NamedParameter (TypeNameSlot (Identifier "x")))
    let shape = Function (FunctionShape (TypeNameSlot (Identifier "f")) (FixedParameters [argument]))
    let body = Block [BlockStatement (ReturnStatement (Just (IdentifierExpression (Identifier "x"))))]
    checkExternal "int f(int x);" (DeclarationItem (Declaration int (Just ((shape, Nothing) :| []))))
    checkExternal "int f(int x) { return x; }" (FunctionDefinitionItem (FunctionDefinition int shape body))
    let pointer = Pointer (PointerShape (PointerLayer [] :| []) shape)
    checkExternal "int *f(int x) {}" (FunctionDefinitionItem (FunctionDefinition int pointer (Block [])))
    let structure = SpecifierQualifierList [] (StructSpecifier (StructOrUnionReference (Identifier "S")) :| [])
    checkExternal "struct S;" (DeclarationItem (Declaration structure Nothing))

malformedExternalItems :: Property
malformedExternalItems =
    withTests 1 $
        property $
            traverse_
                rejectExternal
                ["int x {}", "int (*f)(void) {}", "int f(void) {", "int f(void) {}, x;", "int f(void), x {}"]

tests :: TestTree
tests =
    testGroup
        "External declarations"
        [ testPropertyNamed "Distinguishes declarations and definitions" "externalItems" externalItems
        , testPropertyNamed "Rejects malformed external declarations" "malformedExternalItems" malformedExternalItems
        ]
