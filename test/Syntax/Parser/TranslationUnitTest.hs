{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.TranslationUnitTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Text qualified as Text

import Hedgehog (Property, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (errorBundlePretty)

import Cverity.Syntax.AST.TranslationUnit (TranslationUnit (TranslationUnit))
import Cverity.Syntax.Parser (parse, parseTranslationUnit)
import Cverity.Syntax.Parser.ExternalDeclaration (externalDeclaration)

completeFile :: Property
completeFile = withTests 1 $ property $ do
    let fragments =
            "struct Point { int x; };"
                :| [ "int get_x(struct Point *p);"
                   , "int get_x(struct Point *p) { return p->x; }"
                   , "int main(void) { struct Point p = {.x = 1}; return get_x(&p); }"
                   ]
    let source = "/* point.c */\n" <> Text.unlines (toList fragments) <> "// end of file\n"
    case (traverse (parse externalDeclaration "<item>") fragments, parseTranslationUnit "point.c" source) of
        (Left err, _) -> annotate (errorBundlePretty err) >> failure
        (_, Left err) -> annotate (errorBundlePretty err) >> failure
        (Right items, Right actual) -> actual === TranslationUnit items

malformedFiles :: Property
malformedFiles =
    withTests 1 $
        property $
            traverse_
                ( \source -> do
                    annotate (show source)
                    case parseTranslationUnit "invalid.c" source of
                        Left _ -> return ()
                        Right actual -> annotate (show actual) >> failure
                )
                ["", "/* no declarations */", "int x; trailing", "int x; int f(void) {", "int x; return;"]

tests :: TestTree
tests =
    testGroup
        "Translation units"
        [ testPropertyNamed "Parses an entire file in source order" "completeFile" completeFile
        , testPropertyNamed "Rejects empty or malformed files" "malformedFiles" malformedFiles
        ]
