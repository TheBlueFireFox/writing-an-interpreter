module Ast (Program (..), Statement (..), Expression (..), Display (..), Identifier (..), Block (..), BinaryOp (..), UnaryOp (..)) where

import Data.Int (Int64)
import Data.List (intercalate)

class Display a where
    dprint :: a -> String

newtype Program = Program [Statement]
    deriving (Eq, Show)

instance Display Program where
    dprint (Program statements) = concatMap dprint statements

newtype Identifier = Identifier String
    deriving (Eq, Show)

instance Display Identifier where
    dprint (Identifier i) = i

newtype Block = Block [Statement]
    deriving (Eq, Show)

instance Display Block where
    dprint (Block exprs) = concatMap dprint exprs

data UnaryOp
    = Not
    | Neg
    deriving (Eq, Show)

instance Display UnaryOp where
    dprint Not = "!"
    dprint Neg = "-"

data BinaryOp
    = Add
    | Subtract
    | Multiply
    | Divide
    | Equals
    | NotEquals
    | Less
    | Greater
    deriving (Eq, Show)

instance Display BinaryOp where
    dprint Add = "+"
    dprint Subtract = "-"
    dprint Multiply = "*"
    dprint Divide = "/"
    dprint Equals = "=="
    dprint NotEquals = "!="
    dprint Less = "<"
    dprint Greater = ">"

data Statement
    = LetStatement Identifier Expression
    | ReturnStatement Expression
    | ExpressionStatement Expression
    deriving (Eq, Show)

instance Display Statement where
    dprint (LetStatement (Identifier name) expr) = "let " ++ name ++ " = " ++ dprint expr ++ ";"
    dprint (ReturnStatement expr) = "return " ++ dprint expr ++ ";"
    dprint (ExpressionStatement expr) = dprint expr

data Expression
    = IdentExpr Identifier
    | IntegerExpr Int64
    | BooleanExpr Bool
    | StrExpr String
    | InfixExpr BinaryOp Expression Expression
    | PrefixExpr UnaryOp Expression
    | IndExpr Expression Expression -- Object Index
    | ArrExpr [Expression] -- Elements
    | HashExpr [(Expression, Expression)] -- Elements
    | IfExpr Expression Block (Maybe Block) -- Condition Block Block
    | FnExpr [Identifier] Block -- Params Block
    | CallExpr Expression [Expression] -- Function Arguments
    deriving (Eq, Show)

showHelperSingle :: (Display a) => String -> a -> String
showHelperSingle sym expr = "(" ++ sym ++ dprint expr ++ ")"

showHelperTwo :: (Display a1, Display a2) => String -> a1 -> a2 -> String
showHelperTwo sym l r = "(" ++ dprint l ++ " " ++ sym ++ " " ++ dprint r ++ ")"

showHelperIf ::
    (Display a1, Display a2, Display a3) =>
    a1 ->
    a2 ->
    Maybe a3 ->
    String
showHelperIf cond cons alt = "if " ++ dprint cond ++ " " ++ dprint cons ++ maybe "" (\x -> "else " ++ dprint x) alt

instance Display Expression where
    dprint (IdentExpr ident) = dprint ident
    dprint (IntegerExpr lit) = show lit
    dprint (BooleanExpr True) = "true"
    dprint (BooleanExpr False) = "false"
    dprint (StrExpr lit) = lit
    dprint (PrefixExpr op expr) = showHelperSingle (dprint op) expr
    dprint (InfixExpr op l r) = showHelperTwo (dprint op) l r
    dprint (IndExpr obj ind) = "(" ++ dprint obj ++ "[" ++ dprint ind ++ "])"
    dprint (ArrExpr arr) = "[" ++ intercalate ", " (map dprint arr) ++ "]"
    dprint (HashExpr m) = "{" ++ intercalate ", " (map (\(l, r) -> dprint l ++ ": " ++ dprint r) m) ++ "}"
    dprint (IfExpr cond cons alt) = showHelperIf cond cons alt
    dprint (FnExpr param blk) = "fn(" ++ intercalate ", " (map dprint param) ++ ")" ++ dprint blk
    dprint (CallExpr fn param) = dprint fn ++ "(" ++ intercalate ", " (map dprint param) ++ ")"
