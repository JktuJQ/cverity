module Cverity.Syntax.AST.Statement where

import Cverity.Syntax.AST.Declaration (Declaration)
import Cverity.Syntax.AST.Expression (Expression)
import Cverity.Syntax.AST.Statement.Block (Block)
import Cverity.Syntax.AST.Statement.Label (Label, LabelName)

data Statement
    = CompoundStatement (Block Statement)
    | LabeledStatement Label Statement
    | IfStatement Expression Statement (Maybe Statement)
    | SwitchStatement Expression Statement
    | WhileStatement Expression Statement
    | DoWhileStatement Statement Expression
    | ForStatement (Maybe (Either Declaration Expression)) (Maybe Expression) (Maybe Expression) Statement
    | GotoStatement LabelName
    | ContinueStatement
    | BreakStatement
    | ReturnStatement (Maybe Expression)
    | ExpressionStatement (Maybe Expression)
    deriving (Eq, Show)
