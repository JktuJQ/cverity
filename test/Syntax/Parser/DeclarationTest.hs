{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.DeclarationTest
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
import Cverity.Syntax.AST.Declaration.Initializer
    ( Designator (..)
    , Initializer (..)
    , InitializerList (InitializerList)
    )
import Cverity.Syntax.AST.Expression (Expression (IdentifierExpression, Literal, OperatorExpression))
import Cverity.Syntax.AST.Expression.Identifier (Identifier (Identifier))
import Cverity.Syntax.AST.Expression.Literal
    ( IntegerBase (Decimal)
    , IntegerLength (DefaultLength)
    , IntegerLiteral (IntegerConstant)
    , IntegerSuffix (IntegerSuffix)
    , Literal (IntegerLiteral, NullptrLiteral)
    )
import Cverity.Syntax.AST.Expression.Operator
    ( AssignmentOperator (Assign)
    , BinaryOperator (Add, Comma)
    , Operator (AssignmentApplication, BinaryApplication, UnaryApplication)
    , UnaryOperator (Dereference)
    )
import Cverity.Syntax.AST.TypeName.Qualifiers
import Cverity.Syntax.AST.TypeName.Specifiers
import Cverity.Syntax.AST.TypeName.TypeShapes
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser (parse)
import Cverity.Syntax.Parser.Declaration (declaration)
import Cverity.Syntax.Parser.Declaration.Declarators (declarator)
import Cverity.Syntax.Parser.TypeName.TypeShapes (abstractTypeShape)

checkParse :: (Eq a, Show a) => Parser a -> Text -> a -> PropertyT IO ()
checkParse parser source expected = do
    annotate (show source)
    case parse parser "<declaration>" source of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right actual -> actual === expected

rejectParse :: Show a => Parser a -> Text -> PropertyT IO ()
rejectParse parser source = do
    annotate (show source)
    case parse parser "<declaration>" source of
        Left _ -> return ()
        Right actual -> annotate (show actual) >> failure

checkDeclarator
    :: Text -> TypeShape (SpecifierQualifierList Expression) Expression Identifier -> PropertyT IO ()
checkDeclarator = checkParse declarator

decimal :: Integer -> Expression
decimal value = Literal (IntegerLiteral (IntegerConstant Decimal value (IntegerSuffix Nothing DefaultLength)))

namedDeclarators :: Property
namedDeclarators = withTests 1 $ property $ do
    let name = TypeNameSlot . Identifier
    traverse_ (\spelling -> checkDeclarator spelling (name spelling)) ["a", "_p", "value2", "intValue"]
    checkDeclarator "((p))" (name "p")
    traverse_ (rejectParse declarator) ["", "int", "1name", "()", "(*);"]

pointerLayers :: Property
pointerLayers = withTests 1 $ property $ do
    let name = TypeNameSlot (Identifier "p")
    let layers = PointerLayer [ConstQualifier] :| [PointerLayer [VolatileQualifier, RestrictQualifier]]
    checkDeclarator "* const * volatile restrict p" (Pointer (PointerShape layers name))

pointerAndArrayGrouping :: Property
pointerAndArrayGrouping = withTests 1 $ property $ do
    let name = TypeNameSlot (Identifier "a")
    let pointer base = Pointer (PointerShape (PointerLayer [] :| []) base)
    let array size base = Array (ArrayShape base [] (ExpressionBound (decimal size)))
    checkDeclarator "*a[3]" (pointer (array 3 name))
    checkDeclarator "(*a)[3]" (array 3 (pointer name))
    checkDeclarator "a[3][4]" (array 4 (array 3 name))

arrayBounds :: Property
arrayBounds = withTests 1 $ property $ do
    let array qualifiers bound = Array (ArrayShape (TypeNameSlot (Identifier "a")) qualifiers bound)
    let size = IdentifierExpression (Identifier "n")
    let dereference = OperatorExpression (UnaryApplication Dereference size)
    checkDeclarator "a[]" (array [] OmittedBound)
    checkDeclarator "a[const]" (array [ConstQualifier] OmittedBound)
    checkDeclarator "a<:n:>" (array [] (ExpressionBound size))
    checkDeclarator "a[*]" (array [] UnspecifiedVariableBound)
    checkDeclarator "a[const *]" (array [ConstQualifier] UnspecifiedVariableBound)
    checkDeclarator "a[*n]" (array [] (ExpressionBound dereference))
    checkDeclarator "a[static const n]" (array [ConstQualifier] (StaticBound size))
    checkDeclarator "a[const static n]" (array [ConstQualifier] (StaticBound size))

functionParameterOrder :: Property
functionParameterOrder = withTests 1 $ property $ do
    let first =
            Parameter
                (SpecifierQualifierList [] (IntSpecifier :| []))
                (NamedParameter (TypeNameSlot (Identifier "count")))
    let second = Parameter (SpecifierQualifierList [] (CharSpecifier :| [])) (UnnamedParameter Nothing)
    let function parameters = Function (FunctionShape (TypeNameSlot (Identifier "f")) parameters)
    checkDeclarator "f()" (function (FixedParameters []))
    checkDeclarator "f(...)" (function (VariadicParameters []))
    checkDeclarator "f(int count, char)" (function (FixedParameters [first, second]))
    checkDeclarator "f(int count, char, ...)" (function (VariadicParameters [first, second]))

abstractParameters :: Property
abstractParameters = withTests 1 $ property $ do
    let pointer base = Pointer (PointerShape (PointerLayer [] :| []) base)
    let hole = TypeNameSlot ()
    let array = Array (ArrayShape (pointer hole) [] (ExpressionBound (decimal 3)))
    let named = Parameter (SpecifierQualifierList [] (IntSpecifier :| [])) (NamedParameter (TypeNameSlot (Identifier "n")))
    let callback = Function (FunctionShape (pointer hole) (FixedParameters [named]))
    let unnamed base = Parameter (SpecifierQualifierList [] (IntSpecifier :| [])) (UnnamedParameter (Just base))
    let function = FunctionShape (TypeNameSlot (Identifier "f"))
    checkParse abstractTypeShape "*" (pointer hole)
    checkParse abstractTypeShape "[*]" (Array (ArrayShape hole [] UnspecifiedVariableBound))
    checkParse abstractTypeShape "()" (Function (FunctionShape hole (FixedParameters [])))
    checkDeclarator "f(int *, int (*)[3], int (*)(int n))" $
        Function (function (FixedParameters [unnamed (pointer hole), unnamed array, unnamed callback]))
    checkDeclarator "(*fp)(int)" $
        Function
            ( FunctionShape
                (pointer (TypeNameSlot (Identifier "fp")))
                (FixedParameters [Parameter (SpecifierQualifierList [] (IntSpecifier :| [])) (UnnamedParameter Nothing)])
            )

malformedDeclarators :: Property
malformedDeclarators = withTests 1 $ property $ do
    traverse_ (rejectParse declarator) ["*", "(*a[3]", "a[3", "a[1,2]", "f(int,)", "f(int ...)", "f(..., int)"]
    traverse_ (rejectParse declarator) ["a[static]", "a[static const static 4]", "a[const static volatile 4]"]
    traverse_ (rejectParse abstractTypeShape) ["", "a", "[const *]"]

declarationInitializers :: Property
declarationInitializers = withTests 1 $ property $ do
    let name = TypeNameSlot . Identifier
    let pointer = Pointer (PointerShape (PointerLayer [] :| []) (name "p"))
    let values = OperatorExpression (BinaryApplication Comma (decimal 2) (decimal 3))
    let declarators =
            (pointer, Nothing)
                :| [ (name "q", Just (ExpressionInitializer (decimal 1)))
                   , (name "r", Just (ExpressionInitializer values))
                   ]
    checkParse declaration "const int *p, q = 1, r = (2, 3);" $
        Declaration (SpecifierQualifierList [ConstQualifier] (IntSpecifier :| [])) (Just declarators)
    let width = OperatorExpression (BinaryApplication Add (decimal 8) (decimal 9))
    checkParse declaration "unsigned _BitInt(8 + 9) x;" $
        Declaration
            (SpecifierQualifierList [] (UnsignedSpecifier :| [BitIntSpecifier width]))
            (Just ((name "x", Nothing) :| []))
    traverse_ (rejectParse declaration) ["int x", "int x,;", "int x =;", "int int x;"]
    traverse_ (rejectParse declaration) ["_BitInt x;", "_BitInt() x;", "_BitInt(8, 9) x;"]

bracedInitializers :: Property
bracedInitializers = withTests 1 $ property $ do
    let name = TypeNameSlot . Identifier
    let array = Array (ArrayShape (name "a") [] OmittedBound)
    let value = ExpressionInitializer . decimal
    let braced = BracedInitializer . InitializerList
    let declarationWith entry = Declaration (SpecifierQualifierList [] (IntSpecifier :| [])) (Just ((array, Just entry) :| []))
    let sizedArray = Array (ArrayShape (name "a") [] (ExpressionBound (decimal 4)))
    checkParse declaration "int a[4] = {};" $
        Declaration (SpecifierQualifierList [] (IntSpecifier :| [])) (Just ((sizedArray, Just (braced [])) :| []))
    checkParse declaration "int a[] = {1, 2};" $
        declarationWith (braced [([], value 1), ([], value 2)])
    checkParse declaration "int a<: :> = <% {1,}, [2].field = 7, %>;" $
        declarationWith $
            braced
                [ ([], braced [([], value 1)])
                , ([ArrayDesignator (decimal 2), MemberDesignator (Identifier "field")], value 7)
                ]
    traverse_ (rejectParse declaration) ["int a[] = {,};", "int a[] = {1,,};", "int a[] = {{1};"]

designatedInitializers :: Property
designatedInitializers = withTests 1 $ property $ do
    let array = Array (ArrayShape (TypeNameSlot (Identifier "a")) [] OmittedBound)
    let name = IdentifierExpression . Identifier
    let index = OperatorExpression (BinaryApplication Add (decimal 1) (decimal 2))
    let value = OperatorExpression (AssignmentApplication Assign (name "x") (decimal 7))
    let entry = ([ArrayDesignator index], ExpressionInitializer value)
    checkParse declaration "int a[] = {[1 + 2] = x = 7};" $
        Declaration
            (SpecifierQualifierList [] (IntSpecifier :| []))
            (Just ((array, Just (BracedInitializer (InitializerList [entry]))) :| []))
    traverse_
        (rejectParse declaration)
        ["int a[] = {[2] 7};", "int a[] = {[i = 2] = 7};", "int a[] = {[1, 2] = 7};", "int a[] = {[2] = };"]

functionDeclarations :: Property
functionDeclarations = withTests 1 $ property $ do
    let name = TypeNameSlot . Identifier
    let pointer = Pointer . PointerShape (PointerLayer [] :| [])
    let parameter = Parameter (SpecifierQualifierList [] (IntSpecifier :| [])) (NamedParameter (name "n"))
    let function base = Function (FunctionShape base (FixedParameters [parameter]))
    let intDeclaration entry = Declaration (SpecifierQualifierList [] (IntSpecifier :| [])) (Just (entry :| []))
    checkParse declaration "int f(int n);" $
        intDeclaration (function (name "f"), Nothing)
    checkParse declaration "int *f(int n);" $
        intDeclaration (pointer (function (name "f")), Nothing)
    checkParse declaration "int (*fp)(int n) = nullptr;" $
        intDeclaration (function (pointer (name "fp")), Just (ExpressionInitializer (Literal NullptrLiteral)))
    traverse_ (rejectParse declaration) ["int f(int n)", "int f(int n,);", "int f(int n); int g();"]

multipleDeclarators :: Property
multipleDeclarators = withTests 1 $ property $ do
    let name = TypeNameSlot . Identifier
    let array = Array (ArrayShape (name "a") [] (ExpressionBound (decimal 3)))
    let pointer = Pointer (PointerShape (PointerLayer [VolatileQualifier] :| []) (name "p"))
    let function = Function (FunctionShape (name "f") (FixedParameters []))
    let declarators =
            (array, Nothing)
                :| [ (pointer, Just (ExpressionInitializer (Literal NullptrLiteral)))
                   , (function, Nothing)
                   , (name "x", Just (ExpressionInitializer (decimal 7)))
                   ]
    checkParse declaration "const int a[3], *volatile p = nullptr, f(), x = 7;" $
        Declaration (SpecifierQualifierList [ConstQualifier] (IntSpecifier :| [])) (Just declarators)
    traverse_ (rejectParse declaration) ["int ,x;", "int x,,y;", "int x, *;", "int f(), a[3],;"]

aggregateDeclarations :: Property
aggregateDeclarations = withTests 1 $ property $ do
    let name = TypeNameSlot . Identifier
    let specifier value = SpecifierQualifierList [] (value :| [])
    let int = specifier IntSpecifier
    let ordinary field = FieldGroup int (Just (NamedField (name field) :| []))
    let bits = BitField (Just (name "flags")) (decimal 3)
    let unnamedBits = BitField Nothing (decimal 1)
    let bitFields = FieldGroup (specifier UnsignedSpecifier) (Just (bits :| [unnamedBits]))
    let anonymous = UnionSpecifier (StructOrUnionDefinition Nothing (ordinary "x" :| []))
    let anonymousMember = FieldGroup (specifier anonymous) Nothing
    let body = anonymousMember :| [bitFields]
    let record = StructSpecifier (StructOrUnionDefinition (Just (Identifier "S")) body)
    checkParse declaration "struct S { union { int x; }; unsigned flags : 3, : 1; } value;" $
        Declaration (specifier record) (Just ((name "value", Nothing) :| []))
    checkParse declaration "struct S;" $
        Declaration (specifier (StructSpecifier (StructOrUnionReference (Identifier "S")))) Nothing
    checkParse declaration "union U;" $
        Declaration (specifier (UnionSpecifier (StructOrUnionReference (Identifier "U")))) Nothing
    let returnType = specifier (StructSpecifier (StructOrUnionReference (Identifier "T")))
    let argumentType = specifier (StructSpecifier (StructOrUnionReference (Identifier "U")))
    let arguments = FixedParameters [Parameter argumentType (UnnamedParameter Nothing)]
    let pointer = Pointer (PointerShape (PointerLayer [] :| []) (name "callback"))
    let callback = FieldGroup returnType (Just (NamedField (Function (FunctionShape pointer arguments)) :| []))
    let callbackRecord = StructSpecifier (StructOrUnionDefinition (Just (Identifier "S")) (callback :| []))
    checkParse declaration "struct S { struct T (*callback)(struct U); };" $
        Declaration (specifier callbackRecord) Nothing
    traverse_
        (rejectParse declaration)
        ["int;", "struct;", "struct S {};", "struct S { int; };", "union U { int x = 1; };"]

enumerationDeclarations :: Property
enumerationDeclarations = withTests 1 $ property $ do
    let tag = Identifier "E"
    let underlying = SpecifierQualifierList [] (UnsignedSpecifier :| [IntSpecifier])
    let entries = Enumerator (Identifier "A") Nothing :| [Enumerator (Identifier "B") (Just (decimal 4))]
    checkParse declaration "enum { A };" $
        Declaration
            ( SpecifierQualifierList
                []
                (EnumSpecifier (EnumDefinition Nothing Nothing (Enumerator (Identifier "A") Nothing :| [])) :| [])
            )
            Nothing
    checkParse declaration "enum E : unsigned int { A, B = 4, };" $
        Declaration
            (SpecifierQualifierList [] (EnumSpecifier (EnumDefinition (Just tag) (Just underlying) entries) :| []))
            Nothing
    checkParse declaration "enum E : unsigned int;" $
        Declaration (SpecifierQualifierList [] (EnumSpecifier (EnumForwardDeclaration tag underlying) :| [])) Nothing
    checkParse declaration "enum E value;" $
        Declaration
            (SpecifierQualifierList [] (EnumSpecifier (EnumReference tag) :| []))
            (Just ((TypeNameSlot (Identifier "value"), Nothing) :| []))
    traverse_ (rejectParse declaration) ["enum;", "enum E {};", "enum E { A = };", "enum E { A,, B };"]

tests :: TestTree
tests =
    testGroup
        "Declarations"
        [ testGroup
            "Declarators"
            [ testPropertyNamed "Parses named declarators" "namedDeclarators" namedDeclarators
            , testPropertyNamed "Preserves qualified pointer layers" "pointerLayers" pointerLayers
            , testPropertyNamed
                "Parentheses change pointer and array grouping"
                "pointerAndArrayGrouping"
                pointerAndArrayGrouping
            , testPropertyNamed "Parses array bounds and qualifiers" "arrayBounds" arrayBounds
            , testPropertyNamed "Preserves parameter order" "functionParameterOrder" functionParameterOrder
            , testPropertyNamed "Parses abstract parameters and function pointers" "abstractParameters" abstractParameters
            , testPropertyNamed "Rejects malformed declarators" "malformedDeclarators" malformedDeclarators
            ]
        , testPropertyNamed "Parses declaration initializers" "declarationInitializers" declarationInitializers
        , testPropertyNamed "Parses braced initializers" "bracedInitializers" bracedInitializers
        , testPropertyNamed "Parses designated initializers" "designatedInitializers" designatedInitializers
        , testPropertyNamed "Parses function declarations" "functionDeclarations" functionDeclarations
        , testPropertyNamed "Parses structure and union declarations" "aggregateDeclarations" aggregateDeclarations
        , testPropertyNamed "Parses enumeration declarations" "enumerationDeclarations" enumerationDeclarations
        , testPropertyNamed "Parses multiple declarators" "multipleDeclarators" multipleDeclarators
        ]
