module Cverity.Syntax.Parser.ExternalDeclaration where

import Control.Applicative (optional, (<|>))
import Control.Monad (unless)

import Cverity.Syntax.AST.ExternalDeclaration (ExternalDeclaration (..))
import Cverity.Syntax.AST.ExternalDeclaration.FunctionDefinition (FunctionDefinition (FunctionDefinition))
import Cverity.Syntax.AST.TypeName.TypeShapes
    ( ArrayShape (ArrayShape)
    , FunctionShape (FunctionShape)
    , PointerShape (PointerShape)
    , TypeShape (..)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.Declaration (declarationWith)
import Cverity.Syntax.Parser.Declaration.Declarators (declarator)
import Cverity.Syntax.Parser.Statement (block)
import Cverity.Syntax.Parser.TypeName (specifierQualifierList)

externalDeclaration :: Parser ExternalDeclaration
externalDeclaration = do
    specifiers <- specifierQualifierList
    first <- optional declarator
    case first of
        Nothing -> DeclarationItem <$> declarationWith specifiers Nothing
        Just shape ->
            ( do
                body <- block
                let isFunctionDeclarator :: TypeShape specifiers expression name -> Bool
                    isFunctionDeclarator (TypeNameSlot _) = False
                    isFunctionDeclarator (Pointer (PointerShape _ inner)) = isFunctionDeclarator inner
                    isFunctionDeclarator (Array (ArrayShape inner _ _)) = isFunctionDeclarator inner
                    isFunctionDeclarator (Function (FunctionShape (TypeNameSlot _) _)) = True
                    isFunctionDeclarator (Function (FunctionShape inner _)) = isFunctionDeclarator inner
                unless (isFunctionDeclarator shape) (fail "expected a function declarator before the body")
                return (FunctionDefinitionItem (FunctionDefinition specifiers shape body))
            )
                <|> DeclarationItem <$> declarationWith specifiers first
