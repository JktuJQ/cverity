{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.TypeNameTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)

import Text.Megaparsec (errorBundlePretty)

import Hedgehog (Property, PropertyT, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)

import Cverity.Syntax.AST.Expression (Expression (IdentifierExpression))
import Cverity.Syntax.AST.Expression.Identifier (Identifier (Identifier))
import Cverity.Syntax.AST.TypeName (TypeName (TypeName))
import Cverity.Syntax.AST.TypeName.Qualifiers
    ( PointerLayer (PointerLayer)
    , TypeQualifier (ConstQualifier, RestrictQualifier, VolatileQualifier)
    )
import Cverity.Syntax.AST.TypeName.Specifiers
    ( SpecifierQualifierList (SpecifierQualifierList)
    , TypeSpecifier (CharSpecifier, IntSpecifier, LongSpecifier, UnsignedSpecifier, VoidSpecifier)
    )
import Cverity.Syntax.AST.TypeName.TypeShapes
    ( ArrayBound (ExpressionBound)
    , ArrayShape (ArrayShape)
    , FunctionParameters (VariadicParameters)
    , FunctionShape (FunctionShape)
    , Parameter (Parameter)
    , ParameterShape (NamedParameter, UnnamedParameter)
    , PointerShape (PointerShape)
    , TypeShape (Array, Function, Pointer, TypeNameSlot)
    )
import Cverity.Syntax.Parser (parse)
import Cverity.Syntax.Parser.TypeName (typeName)

checkTypeName :: Text -> TypeName Expression -> PropertyT IO ()
checkTypeName source expected = do
    annotate (show source)
    case parse typeName "<type-name>" source of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right actual -> actual === expected

rejectTypeName :: Text -> PropertyT IO ()
rejectTypeName source = do
    annotate (show source)
    case parse typeName "<type-name>" source of
        Left _ -> return ()
        Right actual -> annotate (show actual) >> failure

specifiersAndQualifiers :: Property
specifiersAndQualifiers = withTests 1 $ property $ do
    checkTypeName "void" (TypeName (SpecifierQualifierList [] (VoidSpecifier :| [])) Nothing)
    checkTypeName "unsigned const long long volatile" $
        TypeName
            ( SpecifierQualifierList
                [ConstQualifier, VolatileQualifier]
                (UnsignedSpecifier :| [LongSpecifier, LongSpecifier])
            )
            Nothing
    let layers = PointerLayer [VolatileQualifier] :| [PointerLayer [RestrictQualifier]]
    checkTypeName "const int * volatile * restrict" $
        TypeName
            (SpecifierQualifierList [ConstQualifier] (IntSpecifier :| []))
            (Just (Pointer (PointerShape layers (TypeNameSlot ()))))

arrayAndPointerShapes :: Property
arrayAndPointerShapes = withTests 1 $ property $ do
    let hole = TypeNameSlot ()
    let pointer = Pointer . PointerShape (PointerLayer [] :| [])
    let array base = Array (ArrayShape base [] (ExpressionBound (IdentifierExpression (Identifier "n"))))
    let intWith shape = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) (Just shape)
    checkTypeName "int *[n]" (intWith (pointer (array hole)))
    checkTypeName "int (*)[n]" (intWith (array (pointer hole)))

functionShapes :: Property
functionShapes = withTests 1 $ property $ do
    let named =
            Parameter
                (SpecifierQualifierList [] (IntSpecifier :| []))
                (NamedParameter (TypeNameSlot (Identifier "count")))
    let charPointer = Pointer (PointerShape (PointerLayer [] :| []) (TypeNameSlot ()))
    let unnamed =
            Parameter
                (SpecifierQualifierList [ConstQualifier] (CharSpecifier :| []))
                (UnnamedParameter (Just charPointer))
    let pointer = Pointer (PointerShape (PointerLayer [] :| []) (TypeNameSlot ()))
    let shape = Function (FunctionShape pointer (VariadicParameters [named, unnamed]))
    checkTypeName
        "void (*)(int count, const char *, ...)"
        (TypeName (SpecifierQualifierList [] (VoidSpecifier :| [])) (Just shape))

invalidTypeNames :: Property
invalidTypeNames =
    withTests 1 $
        property $
            traverse_
                rejectTypeName
                ["", "const", "unsigned float", "int int", "int x", "int (*x)[n]", "int (*)[", "void (*)(int,)", "int;"]

tests :: TestTree
tests =
    testGroup
        "Type names"
        [ testPropertyNamed "Parses specifiers and qualifiers" "specifiersAndQualifiers" specifiersAndQualifiers
        , testPropertyNamed "Groups arrays and pointers" "arrayAndPointerShapes" arrayAndPointerShapes
        , testPropertyNamed "Parses function pointer parameters" "functionShapes" functionShapes
        , testPropertyNamed "Rejects invalid type names" "invalidTypeNames" invalidTypeNames
        ]
