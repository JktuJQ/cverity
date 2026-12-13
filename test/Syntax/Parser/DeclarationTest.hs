{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.DeclarationTest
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
import Cverity.Syntax.AST.Declaration.Declarator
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
    ( BinaryOperator (Comma)
    , Operator (BinaryApplication, UnaryApplication)
    , UnaryOperator (Dereference)
    )
import Cverity.Syntax.AST.TypeName
    ( PointerLayer (PointerLayer)
    , TypeQualifier (ConstQualifier, RestrictQualifier, VolatileQualifier)
    , TypeSpecifier (CharSpecifier, IntSpecifier)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser (parse)
import Cverity.Syntax.Parser.Declaration (declaration)
import Cverity.Syntax.Parser.Declaration.Declarators (abstractDeclarator, declarator, namedDeclarator)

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

checkDeclarator :: Text -> Declarator Expression Identifier -> PropertyT IO ()
checkDeclarator = checkParse declarator

decimal :: Integer -> Expression
decimal value = Literal (IntegerLiteral (IntegerConstant Decimal value (IntegerSuffix Nothing DefaultLength)))

namedDeclarators :: Property
namedDeclarators = withTests 1 $ property $ do
    let name = DeclaratorName . Identifier
    traverse_ (\spelling -> checkParse namedDeclarator spelling (name spelling)) ["a", "_p", "value2", "intValue"]
    checkDeclarator "((p))" (name "p")
    traverse_ (rejectParse namedDeclarator) ["", "int", "1name", "*p", "a[3]", "f()"]
    traverse_ (rejectParse declarator) ["()", "(*);", "int"]

pointerLayers :: Property
pointerLayers = withTests 1 $ property $ do
    let name = DeclaratorName (Identifier "p")
    let layers = PointerLayer [ConstQualifier] :| [PointerLayer [VolatileQualifier, RestrictQualifier]]
    checkDeclarator "* const * volatile restrict p" (Pointer (PointerDeclarator layers name))

pointerAndArrayGrouping :: Property
pointerAndArrayGrouping = withTests 1 $ property $ do
    let name = DeclaratorName (Identifier "a")
    let pointer base = Pointer (PointerDeclarator (PointerLayer [] :| []) base)
    let array size base = Array (ArrayDeclarator base [] (ExpressionBound (decimal size)))
    checkDeclarator "*a[3]" (pointer (array 3 name))
    checkDeclarator "(*a)[3]" (array 3 (pointer name))
    checkDeclarator "a[3][4]" (array 4 (array 3 name))

arrayBounds :: Property
arrayBounds = withTests 1 $ property $ do
    let array qualifiers bound = Array (ArrayDeclarator (DeclaratorName (Identifier "a")) qualifiers bound)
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
    let first = Parameter [] (IntSpecifier :| []) (NamedParameter (DeclaratorName (Identifier "count")))
    let second = Parameter [] (CharSpecifier :| []) (UnnamedParameter Nothing)
    let function parameters = Function (FunctionDeclarator (DeclaratorName (Identifier "f")) parameters)
    checkDeclarator "f()" (function (FixedParameters []))
    checkDeclarator "f(...)" (function (VariadicParameters []))
    checkDeclarator "f(int count, char)" (function (FixedParameters [first, second]))
    checkDeclarator "f(int count, char, ...)" (function (VariadicParameters [first, second]))

abstractParameters :: Property
abstractParameters = withTests 1 $ property $ do
    let pointer base = Pointer (PointerDeclarator (PointerLayer [] :| []) base)
    let hole = DeclaratorName ()
    let array = Array (ArrayDeclarator (pointer hole) [] (ExpressionBound (decimal 3)))
    let named = Parameter [] (IntSpecifier :| []) (NamedParameter (DeclaratorName (Identifier "n")))
    let callback = Function (FunctionDeclarator (pointer hole) (FixedParameters [named]))
    let unnamed base = Parameter [] (IntSpecifier :| []) (UnnamedParameter (Just base))
    let function = FunctionDeclarator (DeclaratorName (Identifier "f"))
    checkParse abstractDeclarator "*" (pointer hole)
    checkParse abstractDeclarator "[*]" (Array (ArrayDeclarator hole [] UnspecifiedVariableBound))
    checkParse abstractDeclarator "()" (Function (FunctionDeclarator hole (FixedParameters [])))
    checkDeclarator "f(int *, int (*)[3], int (*)(int n))" $
        Function (function (FixedParameters [unnamed (pointer hole), unnamed array, unnamed callback]))
    checkDeclarator "(*fp)(int)" $
        Function
            ( FunctionDeclarator
                (pointer (DeclaratorName (Identifier "fp")))
                (FixedParameters [Parameter [] (IntSpecifier :| []) (UnnamedParameter Nothing)])
            )

malformedDeclarators :: Property
malformedDeclarators = withTests 1 $ property $ do
    traverse_ (rejectParse declarator) ["*", "(*a[3]", "a[3", "a[1,2]", "f(int,)", "f(int ...)", "f(..., int)"]
    traverse_ (rejectParse declarator) ["a[static]", "a[static const static 4]", "a[const static volatile 4]"]
    traverse_ (rejectParse abstractDeclarator) ["", "a", "[const *]"]

declarationInitializers :: Property
declarationInitializers = withTests 1 $ property $ do
    let name = DeclaratorName . Identifier
    let pointer = Pointer (PointerDeclarator (PointerLayer [] :| []) (name "p"))
    let values = OperatorExpression (BinaryApplication Comma (decimal 2) (decimal 3))
    let declarators =
            InitDeclarator pointer Nothing
                :| [ InitDeclarator (name "q") (Just (decimal 1))
                   , InitDeclarator (name "r") (Just values)
                   ]
    checkParse declaration "const int *p, q = 1, r = (2, 3);" $
        Declaration [ConstQualifier] (IntSpecifier :| []) declarators
    traverse_ (rejectParse declaration) ["int x", "int x,;", "int x =;", "int int x;"]

functionDeclarations :: Property
functionDeclarations = withTests 1 $ property $ do
    let name = DeclaratorName . Identifier
    let pointer = Pointer . PointerDeclarator (PointerLayer [] :| [])
    let parameter = Parameter [] (IntSpecifier :| []) (NamedParameter (name "n"))
    let function base = Function (FunctionDeclarator base (FixedParameters [parameter]))
    let intDeclaration entry = Declaration [] (IntSpecifier :| []) (entry :| [])
    checkParse declaration "int f(int n);" $
        intDeclaration (InitDeclarator (function (name "f")) Nothing)
    checkParse declaration "int *f(int n);" $
        intDeclaration (InitDeclarator (pointer (function (name "f"))) Nothing)
    checkParse declaration "int (*fp)(int n) = nullptr;" $
        intDeclaration (InitDeclarator (function (pointer (name "fp"))) (Just (Literal NullptrLiteral)))
    traverse_ (rejectParse declaration) ["int f(int n)", "int f(int n,);", "int f(int n); int g();"]

multipleDeclarators :: Property
multipleDeclarators = withTests 1 $ property $ do
    let name = DeclaratorName . Identifier
    let array = Array (ArrayDeclarator (name "a") [] (ExpressionBound (decimal 3)))
    let pointer = Pointer (PointerDeclarator (PointerLayer [VolatileQualifier] :| []) (name "p"))
    let function = Function (FunctionDeclarator (name "f") (FixedParameters []))
    let declarators =
            InitDeclarator array Nothing
                :| [ InitDeclarator pointer (Just (Literal NullptrLiteral))
                   , InitDeclarator function Nothing
                   , InitDeclarator (name "x") (Just (decimal 7))
                   ]
    checkParse declaration "const int a[3], *volatile p = nullptr, f(), x = 7;" $
        Declaration [ConstQualifier] (IntSpecifier :| []) declarators
    traverse_ (rejectParse declaration) ["int ,x;", "int x,,y;", "int x, *;", "int f(), a[3],;"]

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
        , testPropertyNamed "Parses function declarations" "functionDeclarations" functionDeclarations
        , testPropertyNamed "Parses multiple declarators" "multipleDeclarators" multipleDeclarators
        ]
